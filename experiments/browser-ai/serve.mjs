import http from 'node:http';
import {readFile, mkdir, writeFile} from 'node:fs/promises';
import {randomUUID} from 'node:crypto';
import {fileURLToPath} from 'node:url';
import path from 'node:path';

const root = path.dirname(fileURLToPath(import.meta.url));
const port = Number(process.argv[2] || 8765);
const types = {'.html': 'text/html', '.js': 'text/javascript', '.mjs': 'text/javascript',
  '.json': 'application/json', '.wasm': 'application/wasm', '.wgsl': 'text/plain'};
http.createServer(async (request, response) => {
  try {
    if (request.method === 'POST' && request.url === '/device-results') {
      if (request.headers['content-type'] !== 'application/json' ||
          request.headers['sec-fetch-site'] !== 'same-origin') {
        response.writeHead(403).end(); return;
      }
      let body = '';
      for await (const chunk of request) {
        body += chunk;
        if (Buffer.byteLength(body) > 262144) { response.writeHead(413).end(); return; }
      }
      let report;
      try { report = JSON.parse(body); } catch { response.writeHead(400).end(); return; }
      if (report?.kind !== 'connect4-device-benchmark' || !report.environment || !report.engines) {
        response.writeHead(400).end(); return;
      }
      const directory = path.join(root, 'device-results');
      await mkdir(directory, {recursive: true});
      const file = `${Date.now()}-${randomUUID()}.json`;
      await writeFile(path.join(directory, file), JSON.stringify(report, null, 2) + '\n', {flag: 'wx'});
      response.writeHead(201, {'Content-Type': 'application/json'}).end(JSON.stringify({file}));
      return;
    }
    if (request.method !== 'GET') { response.writeHead(405).end(); return; }
    const name = decodeURIComponent(new URL(request.url, 'http://local').pathname);
    const target = path.resolve(root, '.' + (name === '/' ? '/index.html' : name));
    if (!target.startsWith(root + path.sep) || target.includes('/node_modules/') || target.includes('/device-results/')) {
      response.writeHead(403).end(); return;
    }
    const body = await readFile(target);
    response.writeHead(200, {'Content-Type': types[path.extname(target)] || 'application/octet-stream',
      'Cache-Control': 'no-store', 'X-Content-Type-Options': 'nosniff'}).end(body);
  } catch { response.writeHead(404).end('Not found'); }
}).listen(port, '0.0.0.0', () => console.log(`Benchmark server listening on port ${port}`));
