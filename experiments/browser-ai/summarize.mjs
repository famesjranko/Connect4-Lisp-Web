import assert from 'node:assert/strict';
import {budgetProfile} from './budget-profile.mjs';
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
for (const [file, ref, suite, key, gpuName, count, repeats] of [
  ['phone-a52s-alpha-beta', 'native-alpha-beta', 'alpha-beta', 'phoneAlphaBeta', 'WebGPU alpha-beta', 15, 6],
  ['phone-a52s-frontier', 'native-frontier', 'gpu-frontier', 'phoneFrontier', 'WebGPU frontier', 30, 4],
]) {
  const paired = read(file);
  const deeperReference = read(ref);
  assert.equal(paired.error, undefined);
  assert.equal(paired.cancelled, false);
  assert.equal(paired.suite, suite);
  assert.equal(paired.comparison.error, undefined);
  assert.equal(paired.comparison.cancelled, false);
  assert.equal(paired.comparison.verifiedSamples, count * repeats * 2);
  assert.equal(paired.environment.gpu.available, true);
  summary[key] = {environment: paired.environment, timings: [], samplesChecked: 0};
  const engineNames = ['TypeScript CPU', gpuName];
  for (const name of engineNames) {
    const engine = paired.engines[name];
    assert.equal(engine.error, undefined);
    assert.equal(engine.rows.length, count);
    assert.equal(new Set(engine.rows.map(r => `${r.fixture}/${r.depth}`)).size, count);
    for (const row of engine.rows) {
      const expected = deeperReference.find(r => r.fixture === row.fixture && r.depth === row.depth);
      assert.ok(expected);
      assert.equal(row.samples.length, repeats);
      for (const sample of row.samples) {
        assert.equal(sample.result.column, expected.column);
        assert.ok(Number.isFinite(sample.result.score));
        assert.ok(Math.abs(sample.result.score - expected.score) <= 0.00005);
        assert.ok(Number.isFinite(sample.roundTripMs) && sample.roundTripMs >= 0);
        summary[key].samplesChecked++;
      }
      const times = row.samples.map(s => s.roundTripMs).sort((a,b) => a-b);
      assert.equal(row.medianMs, (times[repeats / 2 - 1] + times[repeats / 2]) / 2);
      assert.equal(row.minMs, times[0]);
      assert.equal(row.maxMs, times.at(-1));
      summary[key].timings.push({engine: name, fixture: row.fixture, depth: row.depth,
        medianMs: row.medianMs, minMs: row.minMs, maxMs: row.maxMs,
        evaluations: row.samples[0].result.evaluations});
    }
  }
  const expectedOrder = paired.engines[engineNames[0]].rows.flatMap(row =>
    Array.from({length: repeats}, (_, round) => (round % 2 ? [1, 0] : [0, 1]).map(index =>
      ({fixture: row.fixture, depth: row.depth, round, engine: engineNames[index]}))).flat());
  assert.deepEqual(paired.comparison.order, expectedOrder);
  if (suite === 'gpu-frontier') {
    assert.deepEqual(paired.budgetProfile, budgetProfile(paired.engines));
    summary[key].budgetProfile = paired.budgetProfile;
  }
}
summary.bundleSizes = read('bundle-sizes');
writeFileSync(new URL('./results/summary.json', import.meta.url), JSON.stringify(summary, null, 2) + '\n');
console.log('Verified 225 workbench, 300 original phone, 180 paired alpha-beta, and 240 frontier samples, plus three corpus reports. Wrote results/summary.json.');
