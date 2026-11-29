import {benchmark, probe} from './benchmark.mjs';
import {benchmarkPair} from './alpha-beta-benchmark.mjs';
import {budgetProfile} from './budget-profile.mjs';
const $ = id => document.getElementById(id);
const suite = new URLSearchParams(location.search).get('suite');
const frontier = suite === 'gpu-frontier';
const alphaBeta = suite === 'alpha-beta';
const canSave = await fetch('./device-results')
  .then(response => response.ok ? response.json() : null)
  .then(config => config?.uploads === true)
  .catch(() => false);
$('save').hidden = !canSave;
const resultAction = canSave ? 'Save the result on workbench.' : 'Use Download JSON to keep the result.';
if (alphaBeta || frontier) {
  document.querySelector('h1').textContent = 'Connect 4 alpha-beta A/B test';
  $('description').textContent = 'Compare TypeScript CPU and full WebGPU alpha-beta at depths 4, 6, and 8. Each result is checked against the original Lisp engine. Keep this page open.';
  $('lisp').closest('p').hidden = true;
  if (frontier) {
    document.querySelector('h1').textContent = 'Connect 4 wider GPU search test';
    $('description').textContent = 'Compare CPU and wider GPU search at depths 1–10 on three positions. Results show which tested depths fit 100 ms, 250 ms, and 1 second. Keep this page open; testing can take several minutes.';
  }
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
  if (result.budgetProfile) {
    lines.push('\nLargest tested depth within each latency threshold (median / all samples):');
    for (const row of result.budgetProfile.rows) {
      lines.push(`${row.engine}, ${row.fixture}, ${row.budgetMs} ms: ${row.medianDepth ?? 'none'} / ${row.allSamplesDepth ?? 'none'}`);
    }
    lines.push('Observed timings only; these are not guaranteed deadlines.');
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
    if (alphaBeta || frontier) {
      result.suite = suite;
      const response = await fetch(frontier ? './results/native-frontier.json' : './results/native-alpha-beta.json');
      if (!response.ok) throw new Error(`Reference fetch failed: HTTP ${response.status}`);
      const options = frontier ? {engines: [['TypeScript CPU', './cpu/dist/engine.js'],
        ['WebGPU frontier', './gpu-frontier/gpu.mjs']], repeats: 4,
        depths: Array.from({length: 10}, (_, i) => i + 1), names: ['empty', 'midgame', 'block']} : {};
      result.comparison = await benchmarkPair({...options, reference: await response.json(), signal: controller.signal,
        onProgress: message => { $('status').textContent = message; }});
      result.engines = result.comparison.engines;
      delete result.comparison.engines;
      result.cancelled = result.comparison.cancelled;
      if (frontier && !result.comparison.error) result.budgetProfile = budgetProfile(result.engines);
      display();
      $('status').textContent = result.comparison.error
        ? `Test stopped: ${result.comparison.error}. ${resultAction}`
        : `Finished. All measured moves and scores matched Lisp. ${resultAction}`;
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
    const status = result.cancelled ? 'Cancelled. Partial results are available.' : 'Finished.';
    $('status').textContent = `${status} ${resultAction}`;
  } catch (error) {
    result.error = String(error);
    $('status').textContent = `Test failed: ${error}`;
  }
  finally {
    $('run').disabled = false;
    $('cancel').disabled = true;
    $('save').disabled = !canSave;
    $('download').disabled = false;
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
