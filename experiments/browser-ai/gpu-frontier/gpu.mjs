import { search as cpuSearch } from "../cpu/dist/engine.js";
import { tables as evaluationTables } from "../gpu/core.mjs";

const WIDTH = 7;
const HEIGHT = 6;
const CAPACITY = WIDTH * HEIGHT;
const MOVE_ORDER = [3, 2, 4, 1, 5, 0, 6];
const MATE = 50_000;
const ENCODED_MATE = 0x47435000;
const LIMIT = 0x7fffffff;
const MAX_DEPTH = 10;
const SPLIT_DEPTH = 3;
const MAX_TASKS = (WIDTH - 1) * WIDTH ** (SPLIT_DEPTH - 1);

// These sizes follow Input, Branch, Result, and workgroup_size in search.wgsl.
const HEADER_WORDS = 6;
const BRANCH_WORDS = WIDTH + 1 + 6 * (MAX_DEPTH - SPLIT_DEPTH + 1);
const RESULT_WORDS = 4;
const RESULT_BYTES = MAX_TASKS * RESULT_WORDS * 4;
const WORKGROUP_SIZE = 16;
const ACTIVE = 1;
const COMPLETE = 2;
const MAX_DISPATCHES = 32;
const DISPATCH_BATCH = 4;

const lineCells = evaluationTables.length - CAPACITY;
const linesByCell = Array.from({length: CAPACITY}, () => []);
for (let start = 0; start < lineCells; start += 4) {
  for (const cell of evaluationTables.subarray(start, start + 4)) {
    linesByCell[cell].push(start);
  }
}
const offsets = [0];
for (const lines of linesByCell) offsets.push(offsets.at(-1) + lines.length);
const tables = Uint32Array.of(...evaluationTables, ...offsets, ...linesByCell.flat());

const floatScore = new Float32Array(1);
const scoreBits = new Int32Array(floatScore.buffer);
let initialization;
let searching = false;

function encode(score) {
  floatScore[0] = Math.abs(score);
  return score < 0 ? -scoreBits[0] : scoreBits[0];
}

function decode(score) {
  scoreBits[0] = Math.abs(score);
  return score < 0 ? -floatScore[0] : floatScore[0];
}

function play(board, column, row, side) {
  board[column] = (board[column] + (1 << 12)) | (side << (2 * row));
  return linesByCell[column * HEIGHT + row].some(start =>
    evaluationTables.subarray(start, start + 4).every(cell =>
      ((board[Math.floor(cell / HEIGHT)] >>> (2 * (cell % HEIGHT))) & 3) === side));
}

function preparePosition(moves, depth) {
  if (!Number.isInteger(depth) || depth < 1 || depth > MAX_DEPTH) {
    throw new RangeError(`Depth must be an integer from 1 to ${MAX_DEPTH}`);
  }
  if (!Array.isArray(moves)) {
    throw new TypeError("moves must be an array of column indices");
  }
  const board = new Uint32Array(WIDTH);
  let side = 1;
  let won = false;
  for (const [index, column] of moves.entries()) {
    if (won || index === CAPACITY) {
      throw new RangeError(`Move ${index + 1} follows a finished game`);
    }
    if (!Number.isInteger(column) || column < 0 || column >= WIDTH) {
      throw new RangeError(`Move ${index + 1} must be an integer column from 0 to 6`);
    }
    const row = board[column] >>> 12;
    if (row === HEIGHT) {
      throw new RangeError(`Move ${index + 1} uses full column ${column}`);
    }
    won = play(board, column, row, side);
    side = 3 - side;
  }
  return { board, side, won };
}

function describeAdapter(info = {}) {
  const { vendor = "", architecture = "", device = "", description = "", isFallbackAdapter } = info;
  const name = [vendor, architecture, device, description].join(" ");
  const software = /swiftshader|llvmpipe|lavapipe|softpipe|software|basic render|\bwarp\b/i.test(name);
  return {
    vendor, architecture, device, description,
    isFallbackAdapter: isFallbackAdapter ?? null,
    classification: software ? "software" : isFallbackAdapter ? "fallback" : "unverified",
  };
}

async function checked(device, enqueue) {
  const filters = ["internal", "out-of-memory", "validation"];
  for (const filter of filters) device.pushErrorScope(filter);
  // Enqueue synchronously while all scopes are active, then drain every scope.
  const operation = new Promise(resolve => resolve(enqueue()));
  const [result, ...scopes] = await Promise.allSettled([
    operation, ...filters.map(() => device.popErrorScope()),
  ]);
  for (const scope of scopes) {
    if (scope.status === "rejected") throw scope.reason;
    if (scope.value) throw new Error(scope.value.message);
  }
  if (result.status === "rejected") throw result.reason;
  return result.value;
}

async function createState() {
  if (!globalThis.navigator?.gpu) {
    throw new Error("WebGPU is unavailable. Use a WebGPU-capable browser and a secure context.");
  }
  const adapter = await navigator.gpu.requestAdapter();
  if (!adapter) throw new Error("WebGPU returned no adapter");
  const adapterInfo = describeAdapter(adapter.info);
  const device = await adapter.requestDevice();
  const state = { adapterInfo, device, lost: null };
  device.lost.then(info => {
    state.lost = new Error(`WebGPU device lost (${info.reason}): ${info.message}`);
  });

  try {
    const response = await fetch(new URL("./search.wgsl", import.meta.url));
    if (!response.ok) throw new Error(`Shader fetch failed (HTTP ${response.status})`);
    const code = await response.text();
    const module = device.createShaderModule({ code });
    const { messages } = await module.getCompilationInfo();
    const errors = messages.filter(message => message.type === "error");
    if (errors.length) {
      throw new Error(errors.map(message =>
        `WGSL ${message.lineNum}:${message.linePos}: ${message.message}`).join("\n"));
    }
    const pipeline = await device.createComputePipelineAsync({
      layout: "auto",
      compute: { module, entryPoint: "search_task" },
    });
    await checked(device, () => {
      const input = device.createBuffer({
        size: (HEADER_WORDS + MAX_TASKS * WIDTH) * 4,
        usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      });
      const constants = device.createBuffer({
        size: tables.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      });
      const branches = device.createBuffer({
        size: MAX_TASKS * BRANCH_WORDS * 4, usage: GPUBufferUsage.STORAGE,
      });
      const results = device.createBuffer({
        size: RESULT_BYTES, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_SRC | GPUBufferUsage.COPY_DST,
      });
      const readback = device.createBuffer({
        size: RESULT_BYTES, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST,
      });
      device.queue.writeBuffer(constants, 0, tables);
      const bindGroup = device.createBindGroup({
        layout: pipeline.getBindGroupLayout(0),
        entries: [input, constants, branches, results].map((buffer, binding) =>
          ({ binding, resource: { buffer } })),
      });
      Object.assign(state, { pipeline, input, results, readback, bindGroup });
    });
    if (state.lost) throw state.lost;
    return state;
  } catch (error) {
    device.destroy();
    throw error;
  }
}

function getState() {
  initialization ??= createState().catch(error => {
    initialization = undefined;
    throw new Error(`WebGPU frontier initialization failed: ${error.message}`, { cause: error });
  });
  return initialization;
}

export async function init() {
  const state = await getState();
  if (state.lost) throw state.lost;
  return { ...state.adapterInfo };
}

function buildFrontier(board, side, played, depth, incumbent, firstColumn) {
  const split = Math.min(depth, SPLIT_DEPTH);
  const rootSign = split % 2 === 0 ? 1 : -1;
  let cpuEvaluations = 0;
  const tasks = [];
  const input = new Int32Array(HEADER_WORDS + MAX_TASKS * WIDTH);

  function child(column, turn, ply) {
    const before = board[column];
    const won = play(board, column, before >>> 12, turn);
    const node = visit(3 - turn, ply, won);
    board[column] = before;
    return node;
  }

  function visit(turn, ply, won) {
    if (won || played + ply === CAPACITY) {
      cpuEvaluations++;
      const winner = ply % 2 === 0 ? -ENCODED_MATE : ENCODED_MATE;
      return { score: Math.max(incumbent, won ? winner : 0) };
    }
    if (ply === split) {
      input.set(board, HEADER_WORDS + tasks.length * WIDTH);
      const node = { score: undefined };
      tasks.push(node);
      return node;
    }

    const children = [];
    for (const move of MOVE_ORDER) {
      if ((board[move] >>> 12) < HEIGHT) children.push(child(move, turn, ply + 1));
    }
    return { children };
  }

  const candidates = [];
  for (const column of MOVE_ORDER) {
    if (column !== firstColumn && (board[column] >>> 12) < HEIGHT) {
      candidates.push({ column, node: child(column, side, 1) });
    }
  }
  const [alpha, beta] = rootSign === 1 ? [incumbent, LIMIT] : [-LIMIT, -incumbent];
  const taskSide = rootSign === 1 ? side : 3 - side;
  input.set([tasks.length, taskSide, played + split, depth - split, alpha, beta]);
  return { input, tasks, candidates, rootSign, cpuEvaluations };
}

function reduce(node, ply, pendingScore) {
  if (!node.children) return node.score ?? pendingScore;
  const best = ply % 2 === 0 ? Math.max : Math.min;
  return best(...node.children.map(child => reduce(child, ply + 1, pendingScore)));
}

function bestMove(candidates, incumbent, pendingScore) {
  let best = incumbent;
  for (const { column, node } of candidates) {
    const score = reduce(node, 1, pendingScore);
    if (score > best.score) best = { column, score };
  }
  return best;
}

async function readBatch(state, tasks, slices, startInput) {
  const { device, input, pipeline, bindGroup, results, readback } = state;
  const byteLength = tasks * RESULT_WORDS * 4;
  try {
    await checked(device, () => {
      if (startInput) {
        device.queue.writeBuffer(input, 0, startInput.subarray(0, HEADER_WORDS + tasks * WIDTH));
        device.queue.writeBuffer(results, 0, new Int32Array(tasks * RESULT_WORDS));
      }
      const encoder = device.createCommandEncoder();
      const pass = encoder.beginComputePass();
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindGroup);
      for (let i = 0; i < slices; i++) {
        pass.dispatchWorkgroups(Math.ceil(tasks / WORKGROUP_SIZE));
      }
      pass.end();
      encoder.copyBufferToBuffer(results, 0, readback, 0, byteLength);
      device.queue.submit([encoder.finish()]);
      return readback.mapAsync(GPUMapMode.READ, 0, byteLength);
    });
    if (state.lost) throw state.lost;
    return new Int32Array(readback.getMappedRange(0, byteLength)).slice();
  } finally {
    if (readback.mapState === "mapped") readback.unmap();
  }
}

async function searchTasks(frontier, incumbent, depth, stats) {
  const { input, tasks, rootSign, candidates } = frontier;
  const state = await getState();
  if (state.lost) throw state.lost;
  const slices = input[3] <= 3 ? 1 : DISPATCH_BATCH;
  while (stats.dispatches < MAX_DISPATCHES) {
    const results = await readBatch(state, tasks.length, slices, stats.dispatches === 0 ? input : null);
    stats.dispatches += slices;
    stats.readbacks++;
    stats.completedTasks = 0;
    stats.gpuEvaluations = 0;
    stats.boundHits = 0;
    stats.frontierCutoffs = 0;
    for (const [index, task] of tasks.entries()) {
      const offset = index * RESULT_WORDS;
      const status = results[offset];
      const count = results[offset + 1];
      stats.gpuEvaluations += count;
      if (status === ACTIVE && count >= 0) continue;

      const score = rootSign * results[offset + 2];
      const cutoff = results[offset + 3];
      if (status !== COMPLETE || count <= 0 || Math.abs(score) > ENCODED_MATE ||
          (cutoff !== 0 && cutoff !== 1) || (cutoff && score > incumbent.score)) {
        throw new Error(`Invalid WebGPU frontier result for task ${index}`);
      }

      // At or below the incumbent the task's upper bound is sufficient to
      // reconstruct max(incumbent, true score).
      task.score = Math.max(incumbent.score, score);
      stats.completedTasks++;
      stats.boundHits += Number(task.score === incumbent.score);
      stats.frontierCutoffs += cutoff;
    }

    // Unfinished nodes lie between these two extremes in the clipped tree.
    // With identical winners the exact score and center-first tie are proved.
    const lower = bestMove(candidates, incumbent, incumbent.score);
    const upper = bestMove(candidates, incumbent, ENCODED_MATE);
    if (lower.column === upper.column && lower.score === upper.score) return lower;
  }
  const pending = tasks.length - stats.completedTasks;
  throw new Error(`WebGPU frontier work limit reached at depth ${depth}; search incomplete (${pending} tasks)`);
}

export async function search(moves, depth) {
  if (searching) throw new Error("A WebGPU frontier search is already running");
  searching = true;
  try {
    const { board, side, won } = preparePosition(moves, depth);
    const stats = {
      cpuEvaluations: 0, gpuEvaluations: 0, tasks: 0, dispatches: 0, readbacks: 0,
      boundedTasks: 0, completedTasks: 0, boundHits: 0, frontierCutoffs: 0,
      incumbentColumn: null, incumbentScore: null,
    };
    if (won || moves.length === CAPACITY) {
      stats.cpuEvaluations = 1;
      return { column: null, score: won ? -MATE : 0, evaluations: 1, ...stats };
    }

    const column = MOVE_ORDER.find(move => (board[move] >>> 12) < HEIGHT);
    const seed = cpuSearch([...moves, column], depth - 1);
    const incumbent = { column, score: encode(-seed.score) };
    let best = incumbent;
    stats.cpuEvaluations = seed.evaluations;
    stats.incumbentColumn = column;
    stats.incumbentScore = decode(incumbent.score);
    if (incumbent.score < ENCODED_MATE) {
      const frontier = buildFrontier(board, side, moves.length, depth, incumbent.score, column);
      stats.cpuEvaluations += frontier.cpuEvaluations;
      stats.tasks = frontier.tasks.length;
      stats.boundedTasks = stats.tasks;
      best = stats.tasks > 0 ? await searchTasks(frontier, incumbent, depth, stats) :
        bestMove(frontier.candidates, incumbent, incumbent.score);
    }
    return {
      column: best.column,
      score: decode(best.score),
      evaluations: stats.cpuEvaluations + stats.gpuEvaluations,
      ...stats,
    };
  } finally {
    searching = false;
  }
}
