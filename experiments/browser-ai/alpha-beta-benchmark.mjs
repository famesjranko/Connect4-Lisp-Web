import {fixtures} from './fixtures.mjs';
import {startSession} from './benchmark.mjs';

const defaultEngines = [
  ['TypeScript CPU', './cpu/dist/engine.js'],
  ['WebGPU alpha-beta', './gpu-ab/gpu.mjs'],
];

function validate(sample, expected) {
  const result = sample.result;
  if (result?.column !== expected.column || !Number.isFinite(result?.score) ||
      Math.abs(result.score - expected.score) > 0.00005 ||
      !Number.isFinite(sample.roundTripMs) || sample.roundTripMs < 0) {
    throw new Error(`Incorrect result for ${expected.fixture} depth ${expected.depth}: ${JSON.stringify(result)}`);
  }
}

function summarize(row) {
  const times = row.samples.map(sample => sample.roundTripMs).sort((a, b) => a - b);
  const middle = times.length / 2;
  Object.assign(row, {medianMs: (times[middle - 1] + times[middle]) / 2,
    minMs: times[0], maxMs: times.at(-1)});
}

// Alternate AB and BA within each position to distribute warm-up and thermal drift.
export async function benchmarkPair({reference, signal, onProgress, repeats = 6,
  depths = [4, 6, 8], names, open = startSession, engines = defaultEngines} = {}) {
  if (engines.length !== 2 || engines[0][0] === engines[1][0]) {
    throw new Error('The paired benchmark needs two distinctly named engines');
  }
  if (!Number.isInteger(repeats) || repeats < 2 || repeats > 20 || repeats % 2) {
    throw new Error('repeats must be an even integer from 2 to 20');
  }
  const cases = fixtures.filter(f => !names || names.includes(f.name)).flatMap(fixture =>
    depths.map(depth => {
      const expected = reference?.find(row => row.fixture === fixture.name && row.depth === depth);
      if (!expected || !Number.isFinite(expected.score)) throw new Error(`Missing reference: ${fixture.name} depth ${depth}`);
      return {...fixture, depth, expected};
    }));
  if (!cases.length) throw new Error('No benchmark cases selected');
  const report = {method: 'Alternating AB/BA; one warmup per engine per case; native SBCL reference',
    repeats, engines: {}, order: [], verifiedSamples: 0, cancelled: false};
  const sessions = [];
  const checkAbort = () => { if (signal?.aborted) throw new Error('Benchmark cancelled'); };
  try {
    for (const [name, module] of engines) {
      checkAbort();
      report.failureAt = {engine: name, phase: 'load'};
      onProgress?.(`${name}: loading`);
      const engine = report.engines[name] = {module, repeats, rows: []};
      try {
        const session = await open(module, {signal});
        sessions.push(session);
        engine.load = session.load;
      } catch (error) { engine.error = String(error); throw error; }
    }
    for (const {name, moves, depth, expected} of cases) {
      const rows = engines.map(() => ({fixture: name, moves, depth, samples: []}));
      onProgress?.(`${name}, depth ${depth}: warming up`);
      for (let engine = 0; engine < sessions.length; engine++) {
        checkAbort();
        report.failureAt = {fixture: name, depth, engine: engines[engine][0], phase: 'warmup'};
        validate(await sessions[engine].search(moves, depth), expected);
      }
      for (let round = 0; round < repeats; round++) {
        for (const engine of round % 2 ? [1, 0] : [0, 1]) {
          checkAbort();
          report.failureAt = {fixture: name, depth, engine: engines[engine][0], phase: 'sample', round};
          onProgress?.(`${name}, depth ${depth}: ${engines[engine][0]}, sample ${round + 1}/${repeats}`);
          const sample = await sessions[engine].search(moves, depth);
          validate(sample, expected);
          rows[engine].samples.push(sample);
          report.verifiedSamples++;
          report.order.push({fixture: name, depth, round, engine: engines[engine][0]});
        }
      }
      for (let engine = 0; engine < engines.length; engine++) {
        summarize(rows[engine]);
        report.engines[engines[engine][0]].rows.push(rows[engine]);
      }
    }
    delete report.failureAt;
  } catch (error) {
    report.error = String(error);
    report.cancelled = Boolean(signal?.aborted);
  } finally { for (const session of sessions) session.close(); }
  return report;
}
