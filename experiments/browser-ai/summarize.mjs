import assert from 'node:assert/strict';
import {readFileSync, writeFileSync} from 'node:fs';

const read = name => JSON.parse(readFileSync(new URL(`./results/${name}.json`, import.meta.url)));
const reference = read('native-sbcl');
const summary = {timings: [], correctness: [], gpuEvidence: {
  workbenchAdapterAvailable: false, phoneWebGpuMeasured: true, phoneAdapterIdentityVerified: false}};
for (const name of ['cpu', 'lisp', 'exhaustive']) {
  const report = read(`browser-${name}`);
  assert.equal(report.error, undefined, `${name} failed`);
  assert.equal(report.rows.length, 15);
  for (const row of report.rows) {
    const expected = reference.find(r => r.fixture === row.fixture && r.depth === row.depth);
    assert.ok(expected);
    assert.equal(row.samples.length, 5);
    for (const sample of row.samples) {
      assert.equal(sample.result.column, expected.column, `${name}/${row.fixture}/${row.depth}`);
      assert.ok(Number.isFinite(sample.result.score));
      assert.ok(Math.abs(sample.result.score - expected.score) <= 0.00005);
      assert.ok(sample.roundTripMs >= 0 && Number.isFinite(sample.roundTripMs));
    }
    const samples = row.samples.map(r => r.roundTripMs).sort((a, b) => a - b);
    assert.equal(row.medianMs, samples[2]);
    if (row.depth === 6) summary.timings.push({engine: name, fixture: row.fixture,
      medianMs: row.medianMs, minMs: row.minMs, maxMs: row.maxMs,
      evaluations: row.samples[0].result.evaluations});
  }
  const parity = read(`${name === 'exhaustive' ? 'exhaustive' : name}-parity`);
  assert.equal(parity.failures.length, 0);
  summary.correctness.push({engine: name, browserSamplesChecked: 75,
    corpusSearches: parity.searches, corpusEvaluations: parity.evaluations});
}
assert.ok(read('browser-gpu').error, 'Revisit hardware measurement status if a GPU becomes available');
const phone = read('phone-a52s');
assert.equal(phone.cancelled, false);
assert.equal(phone.environment.secureContext, true);
assert.equal(phone.environment.gpu.available, true);
summary.phone = {device: 'Samsung Galaxy A52s (user-reported)', environment: phone.environment, timings: [], samplesChecked: 0};
for (const name of ['TypeScript CPU', 'WebGPU', 'Exhaustive CPU control', 'Compiled Lisp CPU']) {
  const report = phone.engines[name];
  assert.equal(report.error, undefined, `${name} failed on phone`);
  assert.equal(report.rows.length, 15);
  for (const row of report.rows) {
    const expected = reference.find(r => r.fixture === row.fixture && r.depth === row.depth);
    assert.ok(expected);
    assert.equal(row.samples.length, 5);
    for (const sample of row.samples) {
      assert.equal(sample.result.column, expected.column);
      assert.ok(Number.isFinite(sample.result.score));
      assert.ok(Math.abs(sample.result.score - expected.score) <= 0.00005);
      assert.ok(Number.isFinite(sample.roundTripMs) && sample.roundTripMs >= 0);
      summary.phone.samplesChecked++;
    }
    assert.equal(row.medianMs, row.samples.map(s => s.roundTripMs).sort((a,b) => a-b)[2]);
    if (row.depth === 6) summary.phone.timings.push({engine: name, fixture: row.fixture,
      medianMs: row.medianMs, minMs: row.minMs, maxMs: row.maxMs});
  }
}
summary.bundleSizes = read('bundle-sizes');
writeFileSync(new URL('./results/summary.json', import.meta.url), JSON.stringify(summary, null, 2) + '\n');
console.log('Verified 225 workbench and 300 phone search samples, plus three corpus reports. Wrote results/summary.json.');
