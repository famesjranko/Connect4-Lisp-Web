import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";
import test, { after, before, mock } from "node:test";
import { search as cpuSearch } from "../cpu/dist/engine.js";
import { fixtures } from "../fixtures.mjs";
import { init, search } from "./gpu.mjs";

const dawn = process.env.CONNECT4_DAWN_MODULE;
const { create, globals } = await import(dawn ? pathToFileURL(resolve(dawn)).href :
  "./.dawn/node_modules/webgpu/index.js");
const shaderURL = new URL("./search.wgsl", import.meta.url);
const shader = await readFile(shaderURL, "utf8");
const corpus = JSON.parse(await readFile(new URL("../results/corpus.json", import.meta.url)));
const native = JSON.parse(await readFile(new URL("../results/native-corpus.json", import.meta.url)));
const nativeDeep = process.env.CONNECT4_FRONTIER_REFERENCE;
const realFetch = globalThis.fetch;
const originalNavigator = Object.getOwnPropertyDescriptor(globalThis, "navigator");
const devices = [];
let shaderCode = shader;
let adapter;

before(async () => {
  Object.assign(globalThis, globals);
  const requestDevice = GPUAdapter.prototype.requestDevice;
  mock.method(GPUAdapter.prototype, "requestDevice", async function (...args) {
    const device = await requestDevice.apply(this, args);
    devices.push(device);
    return device;
  });
  Object.defineProperty(globalThis, "navigator", { configurable: true, value: {
    gpu: create(["backend=vulkan"]),
  } });
  globalThis.fetch = async (url, ...args) => {
    return url.href === shaderURL.href ? new Response(shaderCode) : realFetch(url, ...args);
  };
  adapter = await init();
});

after(async () => {
  for (const device of devices) device.destroy();
  await Promise.all(devices.map(device => device.lost));
  mock.restoreAll();
  Object.defineProperty(globalThis, "navigator", originalNavigator);
  globalThis.fetch = realFetch;
});

function moveAndScore({ column, score }) {
  return [column, score];
}

test("the frontier returns exact CPU scores and reaches depth 10", async t => {
  // Given the five benchmark positions and their optional deep native references.
  const depths = Array.from({ length: 10 }, (_, i) => i + 1);
  const nativeRows = nativeDeep ? JSON.parse(await readFile(nativeDeep)) : [];
  t.diagnostic(`Adapter ${JSON.stringify(adapter)}`);

  // When CPU and GPU search the same moves and depth.
  for (const { name, moves } of fixtures) {
    for (const depth of depths) {
      const actual = await search(moves, depth);

      // Then the result matches the TypeScript engine exactly and the original Lisp reference within its tolerance.
      assert.deepEqual(moveAndScore(actual), moveAndScore(cpuSearch(moves, depth)), `${name}/${depth}`);
      if (nativeDeep) {
        const expected = nativeRows.find(row => row.fixture === name && row.depth === depth);
        assert.equal(actual.column, expected.column, `${name}/${depth} native move`);
        assert.ok(Math.abs(actual.score - expected.score) <= 0.00005, `${name}/${depth} native score`);
      }
      assert.equal(actual.evaluations, actual.cpuEvaluations + actual.gpuEvaluations);
      if (depth >= 8) t.diagnostic(JSON.stringify({ name, depth, ...actual }));
    }
  }
});

test("seeded positions match the original native reference", async () => {
  // Given the seeded corpus and a position sensitive to binary32 product rounding.
  const rounding = { name: "product rounding",
    moves: [1, 3, 0, 3, 3, 1, 1, 1, 3, 2, 0, 4, 5, 1, 4, 3, 1, 5, 6, 0, 4] };
  const cases = [...corpus, rounding];
  const deepCases = new Set(["seeded-1", "seeded-2", "seeded-5", "seeded-6", "seeded-7", "seeded-9"]);

  for (const { name, moves } of cases) {
    for (const depth of deepCases.has(name) ? [1, 2, 4, 6, 8] : [1, 2, 4, 6]) {
      // When both engines search a seeded position.
      const actual = await search(moves, depth);
      const expected = native.find(row => row.fixture === name && row.depth === depth);

      // Then the result matches TypeScript exactly and each available Lisp reference within its tolerance.
      assert.deepEqual(moveAndScore(actual), moveAndScore(cpuSearch(moves, depth)), `${name}/${depth}`);
      if (expected) {
        assert.equal(actual.column, expected.column, `${name}/${depth} native move`);
        assert.ok(Math.abs(actual.score - expected.score) <= 0.00005, `${name}/${depth} native score`);
      }
    }
  }
});

const draw = [
  0, 6, 4, 5, 1, 1, 6, 0, 0, 3, 3, 1, 3, 0, 6, 5, 2, 1, 0, 6, 1,
  4, 6, 6, 2, 2, 2, 1, 2, 4, 2, 4, 5, 5, 5, 5, 3, 3, 3, 0, 4, 4,
];
const diagonal = [0, 1, 1, 2, 6, 2, 2, 3, 6, 3, 5, 3, 3];

test("even and odd plies propagate wins for the correct player", async () => {
  // Given an immediate diagonal win and a board with a threat to block.
  const win = diagonal.slice(0, -1);
  const block = fixtures.find(row => row.name === "block").moves;

  // When the search considers moves at both horizon parities.
  const results = await search(win, 1);
  const blocked = await search(block, 2);

  // Then the first side wins and the second position blocks.
  assert.deepEqual(moveAndScore(results), [3, 50_000]);
  assert.equal(results.tasks, 0);
  assert.deepEqual(moveAndScore(blocked), moveAndScore(cpuSearch(block, 2)));
  assert.equal(blocked.column, 3);
});

test("a won game or full board completes without GPU work", async () => {
  // Given a finished win and a finished draw.
  const histories = [diagonal, draw];

  // When the search receives a terminal history.
  const results = [];
  for (const moves of histories) results.push(await search(moves, 10));

  // Then neither side has a legal move to return.
  assert.deepEqual(results.map(moveAndScore), [[null, -50_000], [null, 0]]);
  for (const result of results) {
    assert.equal(result.evaluations, 1);
    assert.equal(result.readbacks, 0);
  }
});

test("the last legal move fills the board and draws", async () => {
  // Given a legal history with one remaining cell.
  const moves = draw.slice(0, -1);

  // When the search evaluates the sole candidate.
  const result = await search(moves, 10);

  // Then that candidate draws using one terminal evaluation.
  assert.deepEqual(moveAndScore(result), [4, 0]);
  assert.equal(result.evaluations, 1);
  assert.equal(result.tasks, 0);
});

test("equal winning alternatives preserve center-first order", async () => {
  // Given two immediate wins later than the first legal column in center-first order.
  const moves = [1, 6, 2, 6, 3, 5];

  // When the seed and both alternatives are considered.
  const result = await search(moves, 1);

  // Then the earlier alternative in column 4 wins the tie over column 0.
  assert.equal(result.incumbentColumn, 3);
  assert.ok(result.incumbentScore < 50_000);
  assert.deepEqual(moveAndScore(result), [4, 50_000]);
});

test("guaranteed upper bounds prune worse moves without promoting them", async t => {
  // Given an empty board and an otherwise identical GPU shader with an unlimited root window.
  const replacement = "Frame(-0x7fffffff, 0x7fffffff, 0u, 0u, 0u, 0u)";
  shaderCode = shader.replace("Frame(input.alpha, input.beta, 0u, 0u, 0u, 0u)", replacement);
  assert.notEqual(shaderCode, shader);
  const unbounded = await import("./gpu.mjs?unbounded");
  try {
    await unbounded.init();
  } finally {
    shaderCode = shader;
  }

  // When both engines search all frontier tasks at depth 8.
  const bounded = await search([], 8);
  const full = await unbounded.search([], 8);

  // Then the worse branches cannot replace the incumbent when clipped to its score.
  const laterScores = [2, 4, 1, 5, 0, 6].map(column => -cpuSearch([column], 7).score);
  assert.ok(laterScores.every(score => score < 0));
  assert.deepEqual(moveAndScore(bounded), [3, 0]);
  assert.deepEqual(moveAndScore(bounded), moveAndScore(full));
  assert.equal(bounded.tasks, 294);
  assert.equal(bounded.boundedTasks, bounded.tasks);
  assert.ok(bounded.frontierCutoffs > 0);
  assert.ok(bounded.boundHits > bounded.frontierCutoffs);
  assert.ok(bounded.gpuEvaluations < full.gpuEvaluations);
  assert.ok(bounded.dispatches > bounded.readbacks);
  t.diagnostic(`Depth 8 empty board GPU leaves with bound ${bounded.gpuEvaluations}, unlimited ${full.gpuEvaluations}`);
});

test("interval reduction can prove the root result while tasks remain active", async () => {
  // Given a depth-9 empty board whose frontier has uneven task lengths.
  const moves = [];

  // When the host reduces a mix of completed and unfinished scores.
  const result = await search(moves, 9);

  // Then it proves the exact root answer after one batch.
  assert.deepEqual(moveAndScore(result), [3, 11]);
  assert.ok(result.completedTasks > 0 && result.completedTasks < result.tasks);
  assert.equal(result.dispatches, 4);
  assert.equal(result.readbacks, 1);
});

test("an exact improvement beyond the incumbent can win the reduction", async () => {
  // Given a position with a better alternative after the seed is searched.
  const { moves } = corpus.find(row => row.name === "seeded-39");

  // When the frontier searches alternatives to column 3.
  const result = await search(moves, 4);

  // Then the alternative that beats the incumbent wins.
  assert.deepEqual(moveAndScore(result), [2, -6]);
  assert.ok(result.incumbentScore < result.score);
  assert.ok(result.frontierCutoffs > 0);
});

test("search rejects invalid histories and depths", async () => {
  // Given malformed moves, a full column, a continued game, and unsupported depths.
  const cases = [
    [null, 1, /must be an array/],
    [Array(1), 1, /must be an integer column/],
    [[-1], 1, /must be an integer column/],
    [[1.5], 1, /must be an integer column/],
    [[7], 1, /must be an integer column/],
    [Array(7).fill(0), 1, /uses full column/],
    [[...diagonal, 4], 1, /follows a finished game/],
    [[...draw, 2], 1, /follows a finished game/],
    [[], 0, /Depth must be an integer/],
    [[], 11, /Depth must be an integer/],
  ];

  for (const [moves, depth, message] of cases) {
    // When search receives one invalid input.
    const result = search(moves, depth);

    // Then it rejects with the specific validation error.
    await assert.rejects(result, message);
  }
});

test("an incomplete dispatch budget rejects and permits the next search", async () => {
  // Given a shader that takes one stack step per dispatch.
  shaderCode = shader.replace("STEPS_PER_DISPATCH = 2048u", "STEPS_PER_DISPATCH = 1u");
  assert.notEqual(shaderCode, shader);
  const bounded = await import("./gpu.mjs?short-dispatch");
  try {
    await bounded.init();
  } finally {
    shaderCode = shader;
  }

  // When a search exceeds the budget and the next search fits it.
  const incomplete = bounded.search([], 9);
  const expectedError = /work limit reached at depth 9; search incomplete/;

  // Then the incomplete call rejects and partial task state does not leak.
  await assert.rejects(incomplete, expectedError);
  const next = await bounded.search([], 2);
  assert.deepEqual(moveAndScore(next), moveAndScore(cpuSearch([], 2)));
  assert.equal(next.evaluations, 49);
  assert.equal(next.readbacks, 1);
});
