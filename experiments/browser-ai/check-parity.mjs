import {readFileSync, writeFileSync} from 'node:fs';
import {pathToFileURL} from 'node:url';
import path from 'node:path';

const modulePath = process.argv[2] || './experiments/browser-ai/cpu/dist/engine.js';
const engine = await import(pathToFileURL(path.resolve(modulePath)));
if (engine.init) await engine.init();
const corpus = JSON.parse(readFileSync(new URL('./results/corpus.json', import.meta.url)));
const reference = JSON.parse(readFileSync(new URL('./results/native-corpus.json', import.meta.url)));
const failures = [];
let evaluations = 0;
for (const expected of reference) {
  const {moves} = corpus.find(f => f.name === expected.fixture);
  const actual = await engine.search(moves, expected.depth);
  if (actual.column !== expected.column || !Number.isFinite(actual.score) || Math.abs(actual.score - expected.score) > 0.00005) {
    failures.push({fixture: expected.fixture, depth: expected.depth, expected, actual});
  }
  if (expected.depth === 2 && engine.evaluate) {
    for (const player of ['x', 'o']) {
      const actual = await engine.evaluate(moves, player);
      const wanted = expected[player === 'x' ? 'heuristicX' : 'heuristicO'];
      if (!Number.isFinite(actual) || Math.abs(actual - wanted) > 0.00005) failures.push({fixture: expected.fixture, player, expected: wanted, actual});
      evaluations++;
    }
  }
}
const report = JSON.stringify({module: modulePath, searches: reference.length, evaluations,
  scoreTolerance: 0.00005, failures}, null, 2);
if (process.argv[3]) writeFileSync(process.argv[3], report + '\n');
console.log(report);
if (failures.length) process.exitCode = 1;
