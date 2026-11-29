import * as cpu from "./cpu.mjs";
import * as gpu from "./gpu.mjs";

export const fixtures = [
  { name: "empty", moves: [] },
  { name: "opening", moves: [3, 2, 3, 4] },
  { name: "midgame", moves: [3, 2, 4, 3, 2, 4, 1, 5] },
  { name: "win", moves: [0, 6, 1, 6, 2, 5] },
  { name: "block", moves: [6, 0, 6, 1, 5, 2] },
];
export const depths = [2, 4, 6];

function median(samples) {
  const sorted = samples.toSorted((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return sorted.length % 2 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2;
}

export async function benchmark({ rounds = 5 } = {}) {
  if (!Number.isInteger(rounds) || rounds < 1 || rounds > 20) {
    throw new RangeError("Rounds must be an integer from 1 to 20");
  }

  let adapter = null;
  let gpuError = null;
  const started = performance.now();
  try {
    adapter = await gpu.init();
  } catch (error) {
    gpuError = error.message;
  }
  const gpuInitMs = adapter ? performance.now() - started : null;

  async function runGpu(moves, depth, expected) {
    const before = performance.now();
    const result = await gpu.search(moves, depth);
    const elapsed = performance.now() - before;
    if (result.column !== expected.column || result.score !== expected.score ||
        result.evaluations !== expected.evaluations) {
      throw new Error(`WebGPU disagrees with CPU for [${moves}] at depth ${depth}. ` +
        `Expected ${JSON.stringify(expected)}, received ${JSON.stringify(result)}.`);
    }
    return elapsed;
  }

  const rows = [];
  for (const { name, moves } of fixtures) {
    for (const depth of depths) {
      const expected = cpu.search(moves, depth);
      const cpuTimes = [];
      const gpuTimes = [];
      // Round -1 warms the GPU once for each case. The CPU warmed above.
      for (let round = -1; round < rounds; round++) {
        if (round >= 0) {
          const before = performance.now();
          cpu.search(moves, depth);
          cpuTimes.push(performance.now() - before);
        }
        if (adapter && !gpuError) {
          try {
            const elapsed = await runGpu(moves, depth, expected);
            if (round >= 0) gpuTimes.push(elapsed);
          } catch (error) {
            gpuError = error.message;
          }
        }
      }
      rows.push({
        fixture: name, depth, ...expected,
        cpuMs: median(cpuTimes),
        gpuMs: gpuTimes.length === rounds ? median(gpuTimes) : null,
      });
    }
  }
  return { adapter, gpuError, gpuInitMs, rounds, rows };
}
