import {
  buildTree, reduceTree, scoreTotals, tables, LEAF_WORDS, RESULT_WORDS, MAX_LEAVES,
} from "./core.mjs";

const WORKGROUP_SIZE = 64;
const LEAF_BYTES = LEAF_WORDS * Uint32Array.BYTES_PER_ELEMENT;
const RESULT_BYTES = RESULT_WORDS * Uint32Array.BYTES_PER_ELEMENT;
let initialization;
let searching = false;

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
  device.pushErrorScope("internal");
  device.pushErrorScope("out-of-memory");
  device.pushErrorScope("validation");
  let result;
  let enqueueError;
  try {
    result = enqueue();
  } catch (error) {
    enqueueError = error;
  }
  const [operation, ...scopes] = await Promise.allSettled([
    result, device.popErrorScope(), device.popErrorScope(), device.popErrorScope(),
  ]);
  if (enqueueError) throw enqueueError;
  for (const scope of scopes) {
    if (scope.status === "rejected") throw scope.reason;
    if (scope.value) throw new Error(scope.value.message);
  }
  if (operation.status === "rejected") throw operation.reason;
  return operation.value;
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
    const response = await fetch(new URL("./evaluate.wgsl", import.meta.url));
    if (!response.ok) throw new Error(`Shader fetch failed (HTTP ${response.status})`);
    const module = device.createShaderModule({ code: await response.text() });
    const { messages } = await module.getCompilationInfo();
    const errors = messages.filter(message => message.type === "error");
    if (errors.length) {
      throw new Error(errors.map(message =>
        `WGSL ${message.lineNum}:${message.linePos}: ${message.message}`).join("\n"));
    }
    const pipeline = await device.createComputePipelineAsync({
      layout: "auto",
      compute: { module, entryPoint: "evaluate" },
    });
    await checked(device, () => {
      const leaves = device.createBuffer({
        size: MAX_LEAVES * LEAF_BYTES, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      });
      const results = device.createBuffer({
        size: MAX_LEAVES * RESULT_BYTES, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_SRC,
      });
      const readback = device.createBuffer({
        size: MAX_LEAVES * RESULT_BYTES, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST,
      });
      const constants = device.createBuffer({
        size: tables.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      });
      const count = device.createBuffer({
        size: 4, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
      });
      device.queue.writeBuffer(constants, 0, tables);
      const bindGroup = device.createBindGroup({
        layout: pipeline.getBindGroupLayout(0),
        entries: [leaves, constants, results, count].map((buffer, binding) =>
          ({ binding, resource: { buffer } })),
      });
      Object.assign(state, { leaves, results, readback, count, pipeline, bindGroup });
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
    throw new Error(`WebGPU initialization failed: ${error.message}`, { cause: error });
  });
  return initialization;
}

export async function init() {
  const state = await getState();
  if (state.lost) throw state.lost;
  return { ...state.adapterInfo };
}

export async function search(moves, depth) {
  if (searching) throw new Error("A WebGPU search is already running");
  searching = true;
  try {
    const tree = buildTree(moves, depth);
    const state = await getState();
    if (state.lost) throw state.lost;
    if (tree.terminal) return tree.terminal;
    if (tree.leafCount === 0) return reduceTree(tree);

    const { device, leaves, results, readback, count, pipeline, bindGroup } = state;
    const byteLength = tree.leafCount * RESULT_BYTES;
    try {
      await checked(device, () => {
        const leafWords = tree.leafCount * LEAF_WORDS;
        device.queue.writeBuffer(leaves, 0, tree.leaves.subarray(0, leafWords));
        device.queue.writeBuffer(count, 0, Uint32Array.of(tree.leafCount));

        const encoder = device.createCommandEncoder();
        const pass = encoder.beginComputePass();
        pass.setPipeline(pipeline);
        pass.setBindGroup(0, bindGroup);
        pass.dispatchWorkgroups(Math.ceil(tree.leafCount / WORKGROUP_SIZE));
        pass.end();
        encoder.copyBufferToBuffer(results, 0, readback, 0, byteLength);
        device.queue.submit([encoder.finish()]);
        return readback.mapAsync(GPUMapMode.READ, 0, byteLength);
      });

      if (state.lost) throw state.lost;
      const totals = new Uint32Array(readback.getMappedRange(0, byteLength));
      return reduceTree(tree, index => {
        const player = tree.leaves[index * LEAF_WORDS + LEAF_WORDS - 1];
        const offset = index * RESULT_WORDS;
        return scoreTotals(player, totals[offset], totals[offset + 1],
          totals[offset + 2], totals[offset + 3]);
      });
    } finally {
      if (readback.mapState === "mapped") readback.unmap();
    }
  } finally {
    searching = false;
  }
}
