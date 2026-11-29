import test from 'node:test';
import assert from 'node:assert/strict';
import {benchmarkPair} from './alpha-beta-benchmark.mjs';

const reference = [{fixture: 'empty', depth: 4, column: 3, score: 1}];
const selection = {reference, depths: [4], names: ['empty']};

test('Given two engines, when a case runs, then samples alternate order and exclude warmups', async () => {
  // Given two controlled engines return known results and deliberately unsorted timings.
  const calls = [];
  const closed = [];
  const open = async module => {
    const gpu = module.includes('gpu-frontier');
    const times = [999, 9, 1, 5, 7, 3, 11].map(n => n * (gpu ? 10 : 1));
    return {load: {ms: 9999}, search: async () => {
      calls.push(gpu ? 'B' : 'A');
      return {result: {column: 3, score: 1}, roundTripMs: times.shift()};
    }, close: () => closed.push(module)};
  };

  // When the benchmark records six samples per engine.
  const report = await benchmarkPair({...selection, open,
    engines: [['TypeScript CPU', './cpu/dist/engine.js'], ['WebGPU frontier', './gpu-frontier/gpu.mjs']]});

  // Then the known median excludes load and warmup, and both workers close.
  assert.equal(report.error, undefined);
  assert.equal(calls.join(''), 'ABABBAABBAABBA');
  assert.equal(report.engines['TypeScript CPU'].rows[0].medianMs, 6);
  assert.equal(report.engines['WebGPU frontier'].rows[0].medianMs, 60);
  assert.equal(report.verifiedSamples, 12);
  assert.equal(closed.length, 2);
});

test('Given a wrong GPU score, when timed search returns, then the comparison stops without a passing row', async () => {
  // Given the GPU returns a wrong score after its correct warmup.
  let closed = 0;
  const open = async module => {
    let calls = 0;
    return {search: async () => ({result: {column: 3,
      score: module.includes('gpu-ab') && calls++ > 0 ? NaN : 1}, roundTripMs: 2}),
    close: () => closed++};
  };

  // When the benchmark validates measured results.
  const report = await benchmarkPair({...selection, open});

  // Then a wrong result cannot appear as a successful speed measurement.
  assert.match(report.error, /Incorrect result/);
  assert.equal(report.engines['WebGPU alpha-beta'].rows.length, 0);
  assert.equal(report.verifiedSamples, 1);
  assert.equal(closed, 2);
});

test('Given a cancelled run, when another search is due, then no further search starts', async () => {
  // Given cancellation happens immediately after the first measured result.
  const controller = new AbortController();
  let calls = 0;
  let closed = 0;
  const open = async () => ({search: async () => {
    if (++calls === 3) controller.abort();
    return {result: {column: 3, score: 1}, roundTripMs: 2};
  }, close: () => closed++});

  // When the run observes the abort signal between searches.
  const report = await benchmarkPair({...selection, open, signal: controller.signal});

  // Then it stops with an explicit cancellation and releases both workers.
  assert.equal(report.cancelled, true);
  assert.match(report.error, /cancelled/);
  assert.equal(calls, 3);
  assert.equal(closed, 2);
});

test('Given an unavailable GPU, when initialization fails, then the CPU worker closes and the error is retained', async () => {
  // Given the CPU loads successfully and the GPU has no adapter.
  let closed = false;
  const open = async module => {
    if (module.includes('gpu-ab')) throw new Error('No GPU adapter');
    return {close: () => { closed = true; }};
  };

  // When the comparison opens its workers.
  const report = await benchmarkPair({...selection, open});

  // Then unsupported hardware is an explicit missing measurement.
  assert.match(report.engines['WebGPU alpha-beta'].error, /No GPU adapter/);
  assert.equal(report.verifiedSamples, 0);
  assert.equal(closed, true);
});
