import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import test, { after, before, mock } from "node:test";
import { create, globals } from "./.dawn/node_modules/webgpu/index.js";
import { search as cpuSearch } from "../cpu/dist/engine.js";
import { fixtures } from "../fixtures.mjs";
import { init, search } from "./gpu.mjs";

const shaderURL = new URL("./search.wgsl", import.meta.url).href;
const shader = await readFile(new URL(shaderURL), "utf8");
const corpus = JSON.parse(await readFile(new URL("../results/corpus.json", import.meta.url), "utf8"));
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
    return url.href === shaderURL ? new Response(shaderCode) : realFetch(url, ...args);
  };
  adapter = await init();
});

after(async () => {
  // Release Dawn's devices before removing the GPU instance from Node.
  for (const device of devices) device.destroy();
  await Promise.all(devices.map(device => device.lost));
  devices.length = 0;
  mock.restoreAll();
  Object.defineProperty(globalThis, "navigator", originalNavigator);
  globalThis.fetch = realFetch;
});

function branchEvaluations(moves, depth) {
  // Each CPU child search starts with a fresh alpha-beta window.
  let evaluations = 0;
  for (let move = 0; move < 7; move++) {
    if (moves.filter(column => column === move).length < 6) {
      evaluations += cpuSearch([...moves, move], depth - 1).evaluations;
    }
  }
  return evaluations;
}

test("the shader prunes each branch and agrees with the CPU at depths 1–8", async t => {
  // Given the benchmark positions and the CPU's search contract.
  const cases = fixtures.flatMap(fixture =>
    Array.from({length: 8}, (_, index) => ({ ...fixture, depth: index + 1 })));
  const rows = [];

  for (const { name, moves, depth } of cases) {
    // When both engines search the same position and depth.
    const expected = cpuSearch(moves, depth);
    const actual = await search(moves, depth);

    // Then the move and score match exactly and each GPU branch uses CPU alpha-beta leaf counts.
    assert.deepEqual(actual, { ...expected, evaluations: branchEvaluations(moves, depth) },
      `${name} at depth ${depth}`);
    if (depth === 8) {
      rows.push({ name, column: actual.column, score: actual.score,
        cpuLeaves: expected.evaluations, gpuLeaves: actual.evaluations });
    }
  }
  t.diagnostic(`Adapter: ${JSON.stringify(adapter)}`);
  t.diagnostic(`Depth 8: ${JSON.stringify(rows)}`);
});

test("the shader returns exact scores across the seeded corpus", async () => {
  // Given positions of different lengths and one sensitive to product rounding.
  const cases = [...corpus.slice(fixtures.length), {
    name: "product rounding",
    moves: [1, 3, 0, 3, 3, 1, 1, 1, 3, 2, 0, 4, 5, 1, 4, 3, 1, 5, 6, 0, 4],
  }];

  for (const { name, moves } of cases) {
    // When each position is searched at one ply and at four plies.
    for (const depth of [1, 4]) {
      const actual = await search(moves, depth);
      const { column, score } = cpuSearch(moves, depth);

      // Then the two engines return the same move and exact binary32 score.
      assert.deepEqual([actual.column, actual.score], [column, score], `${name} at depth ${depth}`);
    }
  }
});

const draw = [
  0, 6, 4, 5, 1, 1, 6, 0, 0, 3, 3, 1, 3, 0, 6, 5, 2, 1, 0, 6, 1,
  4, 6, 6, 2, 2, 2, 1, 2, 4, 2, 4, 5, 5, 5, 5, 3, 3, 3, 0, 4, 4,
];
const diagonal = [0, 1, 1, 2, 6, 2, 2, 3, 6, 3, 5, 3, 3];
const tiedWins = [1, 6, 2, 6, 3, 5];

test("a win at the depth limit takes precedence over the heuristic", async () => {
  // Given a rising diagonal with one move to play.
  const moves = diagonal.slice(0, -1);

  // When the win is at the depth limit.
  const result = await search(moves, 1);

  // Then the shader returns the winning move and the mate score.
  assert.equal(result.column, 3);
  assert.equal(result.score, 50_000);
});

test("search returns a terminal result on a finished board", async () => {
  // Given histories that end with a win and a draw.
  const histories = [diagonal, draw];

  // When both finished games are searched.
  const results = [];
  for (const history of histories) results.push(await search(history, 8));

  // Then both return no move and the score for the side to play.
  assert.deepEqual(results, [
    { column: null, score: -50_000, evaluations: 1 },
    { column: null, score: 0, evaluations: 1 },
  ]);
});

test("the only legal move fills the board and scores a draw", async () => {
  // Given a draw with the last move still to play.
  const moves = draw.slice(0, -1);

  // When the search tries all root columns.
  const result = await search(moves, 8);

  // Then the shader evaluates just the only legal move and returns zero for the draw.
  assert.deepEqual(result, { column: 4, score: 0, evaluations: 1 });
});

test("equal scores keep the first move in center-first order", async () => {
  // Given two immediate wins in columns 0 and 4.
  const moves = tiedWins;

  // When the search considers both wins.
  const result = await search(moves, 1);

  // Then it chooses column 4 first.
  assert.equal(result.column, 4);
  assert.equal(result.score, 50_000);
});

test("search rejects invalid input", async () => {
  // Given malformed moves, a full column, an ended game, and unsupported depths.
  const cases = [
    [null, 1, /must be an array/],
    [Array(1), 1, /must be an integer column/],
    [[7], 1, /must be an integer column/],
    [Array(7).fill(0), 1, /uses full column/],
    [[...diagonal, 4], 1, /follows a finished game/],
    [[...draw, 2], 1, /follows a finished game/],
    [[], 0, /Depth must be an integer/],
    [[], 9, /Depth must be an integer/],
  ];

  for (const [moves, depth, message] of cases) {
    // When the invalid input is searched.
    const result = search(moves, depth);

    // Then the call rejects with the error for that input.
    await assert.rejects(result, message);
  }
});

test("search rejects an incomplete result and can start a fresh search", async () => {
  // Given a shader that can take only one search step per dispatch.
  shaderCode = shader.replace("STEPS_PER_DISPATCH = 8192u", "STEPS_PER_DISPATCH = 1u");
  assert.notEqual(shaderCode, shader);
  const bounded = await import("./gpu.mjs?short-dispatch");
  try {
    await bounded.init();
  } finally {
    shaderCode = shader;
  }

  // When one search exceeds its total work budget and another fits within it.
  await assert.rejects(bounded.search([], 4), /work limit reached at depth 4; search incomplete/);
  const resumed = await bounded.search([], 2);

  // Then the first call rejects and the next returns the complete result from a clean board.
  assert.deepEqual(resumed, { ...cpuSearch([], 2), evaluations: branchEvaluations([], 2) });
});
