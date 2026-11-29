import {benchmark, probe} from './benchmark.mjs';
import {benchmarkPair} from './alpha-beta-benchmark.mjs';
const $ = id => document.getElementById(id);
const alphaBeta = new URLSearchParams(location.search).get('suite') === 'alpha-beta';
if (alphaBeta) {
  document.querySelector('h1').textContent = 'Connect 4 alpha-beta A/B test';
  $('description').textContent = 'Compare TypeScript CPU and full WebGPU alpha-beta at depths 4, 6, and 8. Each result is checked against the original Lisp engine. Keep this page open.';
  $('lisp').closest('p').hidden = true;
}
let controller;
let result;

function display() {
  const lines = [JSON.stringify(result.environment, null, 2)];
  for (const [name, report] of Object.entries(result.engines)) {
    lines.push(`\n${name}`);
    if (report.error) lines.push(report.error);
    for (const row of report.rows) lines.push(`${row.fixture} depth ${row.depth}: ${row.medianMs.toFixed(1)} ms`);
  }
  $('output').textContent = lines.join('\n');
}

$('run').onclick = async () => {
  controller = new AbortController();
  $('run').disabled = true;
  $('cancel').disabled = false;
  $('save').disabled = $('download').disabled = true;
  result = {kind: 'connect4-device-benchmark', timestamp: new Date().toISOString(),
    environment: {userAgent: navigator.userAgent, hardwareConcurrency: navigator.hardwareConcurrency,
      secureContext: isSecureContext}, engines: {}};
  try {
    result.environment.gpu = await probe().catch(error => ({available: false, reason: String(error)}));
    display();
    if (alphaBeta) {
      result.suite = 'alpha-beta';
      const response = await fetch('./results/native-alpha-beta.json');
      if (!response.ok) throw new Error(`Reference fetch failed: HTTP ${response.status}`);
      result.comparison = await benchmarkPair({reference: await response.json(), signal: controller.signal,
        onProgress: message => { $('status').textContent = message; }});
      result.engines = result.comparison.engines;
      delete result.comparison.engines;
      result.cancelled = result.comparison.cancelled;
      display();
      $('status').textContent = result.comparison.error
        ? `Test stopped: ${result.comparison.error}. Save the result, including the error.`
        : 'Finished. All measured moves and scores matched Lisp. Save the result on workbench.';
      return;
    }
    const engines = [['TypeScript CPU', './cpu/dist/engine.js'], ['WebGPU', './gpu/gpu.mjs'],
      ['Exhaustive CPU control', './gpu/cpu.mjs']];
    if ($('lisp').checked) engines.push(['Compiled Lisp CPU', './lisp/dist/engine.mjs']);
    for (const [name, module] of engines) {
      if (controller.signal.aborted) break;
      $('status').textContent = `${name}: loading`;
      const report = await benchmark(module, {signal: controller.signal,
        onProgress: ({fixture, depth}) => { $('status').textContent = `${name}: ${fixture}, depth ${depth}`; }});
      result.engines[name] = report;
      display();
    }
    result.cancelled = controller.signal.aborted;
    $('status').textContent = result.cancelled ? 'Cancelled. Partial results are available.' : 'Finished. Save the result so it can be compared with the desktop run.';
  } catch (error) {
    result.error = String(error);
    $('status').textContent = `Test failed: ${error}`;
  }
  finally {
    $('run').disabled = false;
    $('cancel').disabled = true;
    $('save').disabled = $('download').disabled = false;
  }
};
$('cancel').onclick = () => controller?.abort();
$('download').onclick = () => {
  const url = URL.createObjectURL(new Blob([JSON.stringify(result, null, 2)], {type: 'application/json'}));
  const a = document.createElement('a');
  a.href = url; a.download = 'connect4-device-result.json'; a.click();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
};
$('save').onclick = async () => {
  $('save').disabled = true;
  try {
    const response = await fetch('./device-results', {method: 'POST', headers: {'Content-Type': 'application/json'}, body: JSON.stringify(result)});
    if (!response.ok) throw new Error(`HTTP ${response.status}`);
    $('status').textContent = `Saved: ${(await response.json()).file}. Tell the agent the test is saved.`;
  } catch (error) {
    $('status').textContent = `Could not save (${error}). Download JSON instead.`;
    $('save').disabled = false;
  }
};
