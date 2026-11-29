import {fixtures} from './fixtures.mjs';

function client() {
  const worker = new Worker(new URL('./benchmark-worker.mjs', import.meta.url), {type: 'module'});
  let serial = 0;
  let cancel;
  return {
    close: () => { worker.terminate(); cancel?.(); },
    call(operation, args = [], module, timeout = 30000) {
      return new Promise((resolve, reject) => {
        const id = ++serial;
        const start = performance.now();
        const timer = setTimeout(() => {
          worker.terminate();
          reject(new Error(`${operation} exceeded ${timeout} ms; worker terminated`));
        }, timeout);
        cancel = () => { clearTimeout(timer); reject(new Error('Benchmark cancelled')); };
        worker.onmessage = ({data}) => {
          if (data.id !== id) return;
          clearTimeout(timer);
          cancel = undefined;
          if (data.error) reject(new Error(data.error));
          else resolve({...data, roundTripMs: performance.now() - start});
        };
        worker.onerror = event => { clearTimeout(timer); reject(new Error(event.message)); };
        worker.postMessage({id, operation, args, module});
      });
    },
  };
}

// Each engine gets a fresh worker; warmups are excluded, measured samples retained.
export async function benchmark(module, {depths = [2, 4, 6], repeats = 5, names, signal, onProgress} = {}) {
  if (!Number.isInteger(repeats) || repeats < 1 || repeats > 20) throw new Error('repeats must be 1..20');
  const rpc = client();
  signal?.addEventListener('abort', rpc.close, {once: true});
  const report = {module, timestamp: new Date().toISOString(), userAgent: navigator.userAgent,
    hardwareConcurrency: navigator.hardwareConcurrency, secureContext: isSecureContext,
    repeats, rows: []};
  try {
    if (signal?.aborted) throw new Error('Benchmark cancelled');
    report.load = await rpc.call('load', [], module);
    for (const fixture of fixtures.filter(f => !names || names.includes(f.name))) {
      for (const depth of depths) {
        onProgress?.({fixture: fixture.name, depth});
        const args = [fixture.moves, depth];
        await rpc.call('search', args);
        const samples = [];
        for (let i = 0; i < repeats; i++) samples.push(await rpc.call('search', args));
        const sorted = samples.map(s => s.roundTripMs).sort((a, b) => a - b);
        report.rows.push({fixture: fixture.name, moves: fixture.moves, depth, samples,
          medianMs: sorted[Math.floor(sorted.length / 2)], minMs: sorted[0], maxMs: sorted.at(-1)});
      }
    }
  } catch (error) { report.error = String(error); }
  finally { signal?.removeEventListener('abort', rpc.close); rpc.close(); }
  return report;
}

export async function probe() {
  if (!navigator.gpu) return {available: false, reason: 'navigator.gpu absent', secureContext: isSecureContext};
  const adapter = await navigator.gpu.requestAdapter();
  if (!adapter) return {available: false, reason: 'requestAdapter returned null'};
  const info = adapter.info;
  return {available: true, info: info ? {vendor: info.vendor, architecture: info.architecture,
    device: info.device, description: info.description, isFallbackAdapter: info.isFallbackAdapter} : null};
}

// A session lets automation collect long benchmarks one search at a time.
export async function startSession(module, {signal} = {}) {
  const rpc = client();
  const close = () => {
    signal?.removeEventListener('abort', close);
    rpc.close();
  };
  signal?.addEventListener('abort', close, {once: true});
  try {
    if (signal?.aborted) throw new Error('Benchmark cancelled');
    const load = await rpc.call('load', [], module);
    return {load, search: (moves, depth) => rpc.call('search', [moves, depth]), close};
  } catch (error) { close(); throw error; }
}

globalThis.connect4Bench = {benchmark, probe, startSession};
