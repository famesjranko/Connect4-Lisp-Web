import { performance } from "node:perf_hooks";
import { search } from "./dist/engine.js";
import { depths, fixtures } from "./fixtures.mjs";

const samples = Number(process.argv[2] ?? 30);
if (!Number.isSafeInteger(samples) || samples < 1) {
  throw new RangeError("Sample count must be a positive integer");
}

const cases = Object.entries(fixtures).flatMap(([fixture, moves]) =>
  depths.map(depth => ({ fixture, moves, depth }))
);
const warmups = 10;
console.log(`Node ${process.version}, ${process.arch}. ${warmups} warmups and ${samples} timed searches per case.`);

for (let i = 0; i < warmups; i++) {
  for (const { moves, depth } of cases) search(moves, depth);
}

const rows = cases.map(({ fixture, moves, depth }) => {
  const times = [];
  let result;
  for (let i = 0; i < samples; i++) {
    const start = performance.now();
    result = search(moves, depth);
    times.push(performance.now() - start);
  }
  times.sort((a, b) => a - b);
  const median = (times[Math.floor((samples - 1) / 2)] + times[Math.floor(samples / 2)]) / 2;
  return {
    fixture,
    depth,
    ...result,
    medianMs: median.toFixed(3),
    p95Ms: times[Math.ceil(samples * 0.95) - 1].toFixed(3),
  };
});
console.table(rows);
