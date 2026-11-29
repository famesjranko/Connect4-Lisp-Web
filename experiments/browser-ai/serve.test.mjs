import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {copyFile, mkdtemp, readFile, rm, stat, writeFile} from 'node:fs/promises';
import http from 'node:http';
import {networkInterfaces, tmpdir} from 'node:os';
import path from 'node:path';
import {createInterface} from 'node:readline';
import test from 'node:test';

const loopback = '127.0.0.1';
const lan = Object.values(networkInterfaces()).flat().find(({family, address}) =>
  family === 'IPv4' && /^(10\.|172\.(1[6-9]|2\d|3[01])\.|192\.168\.)/.test(address))?.address;
const page = '<title>Device benchmark</title>';
const report = {kind: 'connect4-device-benchmark', environment: {secureContext: true}, engines: {}};

async function startServer(t, ...args) {
  const directory = await mkdtemp(path.join(tmpdir(), 'connect4-benchmark-'));
  let server;
  t.after(async () => {
    if (server?.pid && server.exitCode === null && server.signalCode === null) {
      const exited = once(server, 'exit');
      server.kill();
      await exited;
    }
    await rm(directory, {recursive: true, force: true});
  });
  await copyFile(new URL('./serve.mjs', import.meta.url), path.join(directory, 'serve.mjs'));
  await writeFile(path.join(directory, 'index.html'), page);
  server = spawn(process.execPath, ['serve.mjs', '0', ...args], {
    cwd: directory, stdio: ['ignore', 'pipe', 'pipe'],
  });
  const lines = createInterface({input: server.stdout});
  let stderr = '';
  server.stderr.setEncoding('utf8').on('data', chunk => { stderr += chunk; });
  for await (const line of lines) {
    const match = /port (\d+)$/.exec(line);
    assert.ok(match && Number(match[1]) > 0, line);
    return {directory, port: Number(match[1])};
  }
  assert.fail(`Server exited before listening: ${stderr}`);
}

async function send(address, port, options = {}, body) {
  const response = await new Promise((resolve, reject) => {
    const request = http.request({hostname: address, port, agent: false,
      signal: AbortSignal.timeout(5000), ...options}, resolve);
    request.on('error', reject);
    request.end(body);
  });
  response.setEncoding('utf8');
  let text = '';
  for await (const chunk of response) text += chunk;
  return {status: response.statusCode, body: text};
}

function upload(address, port, host = `${address}:${port}`) {
  return send(address, port, {method: 'POST', path: '/device-results',
    headers: {'Host': host, 'Content-Type': 'application/json', 'Sec-Fetch-Site': 'same-origin'},
  }, JSON.stringify(report));
}

test('Given the default server, when a browser connects, then only loopback serves the page', async t => {
  // Given the harness starts without a network option.
  const {port} = await startServer(t);

  // When browsers try the bound address and a second IPv4 address.
  const local = await send(loopback, port);
  const other = send(lan ?? '127.0.0.2', port);

  // Then only the loopback listener serves the harness.
  await assert.rejects(other, {code: 'ECONNREFUSED'});
  assert.deepEqual(local, {status: 200, body: page});
});

test('Given the default server, when a local browser uploads a valid report, then the server saves it privately', async t => {
  // Given the harness listens on loopback.
  const {directory, port} = await startServer(t);

  // When the benchmark page submits a report.
  const response = await upload(loopback, port);

  // Then the response names the saved report and the harness refuses to serve it.
  assert.equal(response.status, 201);
  assert.deepEqual(JSON.parse((await send(loopback, port, {path: '/device-results'})).body), {uploads: true});
  const {file} = JSON.parse(response.body);
  assert.deepEqual(JSON.parse(await readFile(path.join(directory, 'device-results', file), 'utf8')), report);
  const saved = await send(loopback, port, {path: `/device-results/${file}`});
  assert.equal(saved.status, 403);
});

test('Given a download-only loopback listener, when a proxy forwards local headers, then uploads stay disabled', async t => {
  // Given a loopback listener for a phone-facing proxy.
  const {directory, port} = await startServer(t, '--download-only');

  // When the proxy queries the result options and attempts an upload with local headers.
  const options = await send(loopback, port, {path: '/device-results'});
  const response = await upload(loopback, port);

  // Then the page can select download mode and the server writes no report.
  assert.equal(options.status, 200);
  assert.deepEqual(JSON.parse(options.body), {uploads: false});
  assert.equal(response.status, 403);
  await assert.rejects(stat(path.join(directory, 'device-results')), {code: 'ENOENT'});
});

test('Given the default server, when an upload uses a nonlocal hostname, then the server refuses it', async t => {
  // Given a nonlocal hostname resolves to the loopback listener.
  const {directory, port} = await startServer(t);

  // When a page at that hostname makes a same-origin upload.
  const response = await upload(loopback, port, `other.example:${port}`);

  // Then the server rejects the upload before creating its report directory.
  assert.equal(response.status, 403);
  await assert.rejects(stat(path.join(directory, 'device-results')), {code: 'ENOENT'});
});

test('Given an explicitly selected LAN address, when a phone uses the harness, then the page loads without uploads', {
  skip: lan ? false : 'No private IPv4 interface is available',
}, async t => {
  // Given the harness starts on a private interface for phone testing.
  const {directory, port} = await startServer(t, '--host', lan);

  // When a client loads the page and submits a report with a forged local Host header.
  const pageResponse = await send(lan, port);
  const response = await upload(lan, port, `${loopback}:${port}`);

  // Then only the selected address serves the page and no report directory is created.
  assert.deepEqual(pageResponse, {status: 200, body: page});
  assert.deepEqual(JSON.parse((await send(lan, port, {path: '/device-results'})).body), {uploads: false});
  assert.equal(response.status, 403);
  await assert.rejects(stat(path.join(directory, 'device-results')), {code: 'ENOENT'});
  await assert.rejects(send(loopback, port), {code: 'ECONNREFUSED'});
});
