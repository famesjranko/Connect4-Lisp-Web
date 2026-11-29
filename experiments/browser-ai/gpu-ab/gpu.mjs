import { tables as evaluationTables } from "../gpu/core.mjs";

const WIDTH = 7;
const HEIGHT = 6;
const CAPACITY = WIDTH * HEIGHT;
const MOVE_ORDER = [3, 2, 4, 1, 5, 0, 6];
const MATE = 50_000;

// These sizes follow Position, Frame, Branch, and Result in search.wgsl.
const MAX_DEPTH = 8;
const POSITION_WORDS = WIDTH + 3;
const BRANCH_WORDS = WIDTH + 1 + 6 * MAX_DEPTH;
const RESULT_WORDS = 3;
const RESULT_BYTES = WIDTH * RESULT_WORDS * Int32Array.BYTES_PER_ELEMENT;
const ACTIVE = 1;
const COMPLETE = 2;
const FULL = 3;
const MAX_DISPATCHES = 32;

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

let initialization;
let searching = false;

function preparePosition(moves, depth) {
  if (!Number.isInteger(depth) || depth < 1 || depth > MAX_DEPTH) {
    throw new RangeError(`Depth must be an integer from 1 to ${MAX_DEPTH}`);
  }
  if (!Array.isArray(moves)) {
    throw new TypeError("moves must be an array of column indices");
  }
  const position = new Uint32Array(POSITION_WORDS);
  let side = 1;
  let won = false;
  for (const [index, column] of moves.entries()) {
    if (won || index === CAPACITY) {
      throw new RangeError(`Move ${index + 1} follows a finished game`);
    }
    if (!Number.isInteger(column) || column < 0 || column >= WIDTH) {
      throw new RangeError(`Move ${index + 1} must be an integer column from 0 to 6`);
    }
    const row = position[column] >>> 12;
    if (row === HEIGHT) {
      throw new RangeError(`Move ${index + 1} uses full column ${column}`);
    }
    position[column] = (position[column] + (1 << 12)) | (side << (2 * row));
    won = linesByCell[column * HEIGHT + row].some(start =>
      evaluationTables.subarray(start, start + 4).every(cell =>
        ((position[Math.floor(cell / HEIGHT)] >>> (2 * (cell % HEIGHT))) & 3) === side));
    side = 3 - side;
  }
  position.set([side, moves.length, depth], WIDTH);
  return { position, won };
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
      compute: { module, entryPoint: "search_branch" },
    });
    await checked(device, () => {
      const position = device.createBuffer({
        size: POSITION_WORDS * 4, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      });
      const constants = device.createBuffer({
        size: tables.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      });
      const branches = device.createBuffer({
        size: WIDTH * BRANCH_WORDS * 4, usage: GPUBufferUsage.STORAGE,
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
        entries: [position, constants, branches, results].map((buffer, binding) =>
          ({ binding, resource: { buffer } })),
      });
      Object.assign(state, { pipeline, position, results, readback, bindGroup });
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
    throw new Error(`WebGPU alpha-beta initialization failed: ${error.message}`, { cause: error });
  });
  return initialization;
}

export async function init() {
  const state = await getState();
  if (state.lost) throw state.lost;
  return { ...state.adapterInfo };
}

async function readSlice(state, startPosition) {
  const { device, position, pipeline, bindGroup, results, readback } = state;
  try {
    await checked(device, () => {
      if (startPosition) {
        device.queue.writeBuffer(position, 0, startPosition);
        device.queue.writeBuffer(results, 0, new Uint32Array(WIDTH * RESULT_WORDS));
      }
      const encoder = device.createCommandEncoder();
      const pass = encoder.beginComputePass();
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindGroup);
      pass.dispatchWorkgroups(WIDTH);
      pass.end();
      encoder.copyBufferToBuffer(results, 0, readback, 0, RESULT_BYTES);
      device.queue.submit([encoder.finish()]);
      return readback.mapAsync(GPUMapMode.READ);
    });
    if (state.lost) throw state.lost;
    return new Int32Array(readback.getMappedRange()).slice();
  } finally {
    if (readback.mapState === "mapped") readback.unmap();
  }
}

function readResult(results, position) {
  let active = false;
  let column = null;
  let encoded = -Infinity;
  let evaluations = 0;
  for (const [index, move] of MOVE_ORDER.entries()) {
    const offset = index * RESULT_WORDS;
    const status = results[offset];
    const full = (position[move] >>> 12) === HEIGHT;
    if (full ? status !== FULL : status !== ACTIVE && status !== COMPLETE) {
      throw new Error(`Invalid WebGPU alpha-beta status for column ${move}: ${status}`);
    }
    if (status === ACTIVE) active = true;
    if (status !== COMPLETE) continue;

    const count = results[offset + 1];
    const score = results[offset + 2];
    if (count <= 0 || Math.abs(score) > 0x47435000) {
      throw new Error(`Invalid WebGPU alpha-beta result for column ${move}`);
    }
    evaluations += count;
    if (score > encoded) {
      column = move;
      encoded = score;
    }
  }
  if (active) return null;
  if (column === null) throw new Error("WebGPU alpha-beta returned no legal move");
  const magnitude = new Float32Array(Uint32Array.of(Math.abs(encoded)).buffer)[0];
  return { column, score: encoded < 0 ? -magnitude : magnitude, evaluations };
}

export async function search(moves, depth) {
  if (searching) throw new Error("A WebGPU alpha-beta search is already running");
  searching = true;
  try {
    const { position, won } = preparePosition(moves, depth);
    if (won || moves.length === CAPACITY) {
      return { column: null, score: won ? -MATE : 0, evaluations: 1 };
    }

    const state = await getState();
    if (state.lost) throw state.lost;
    for (let dispatch = 0; dispatch < MAX_DISPATCHES; dispatch++) {
      const results = await readSlice(state, dispatch === 0 ? position : undefined);
      const result = readResult(results, position);
      if (result) return result;
    }
    throw new Error(`WebGPU alpha-beta work limit reached at depth ${depth}; search incomplete`);
  } finally {
    searching = false;
  }
}
