import { performance } from "node:perf_hooks";
import { gzipSync } from "node:zlib";
import { readFileSync } from "node:fs";
import { depths, fixtures } from "./fixtures.mjs";

const start = performance.now();
const { search } = await import("./dist/engine.mjs");
const importMs = performance.now() - start;
const bundle = readFileSync(new URL("./dist/engine.mjs", import.meta.url));
console.log({
  runtime: `Node ${process.version} (${process.platform}/${process.arch})`,
  startupMs: Math.round(importMs),
  bytes: bundle.byteLength,
  gzipBytes: gzipSync(bundle, { level: 9 }).byteLength,
});

search([], 4);

const rows = [];
for (const { name, moves } of fixtures) {
  for (const depth of depths) {
    const times = [];
    let result;
    for (let run = 0; run < 3; run++) {
      const started = performance.now();
      result = search(moves, depth);
      times.push(performance.now() - started);
    }
    times.sort((a, b) => a - b);
    rows.push({ fixture: name, depth, ...result, medianMs: Math.round(times[1]) });
  }
}
console.table(rows);
