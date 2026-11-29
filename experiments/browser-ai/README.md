# Browser engine experiment

This directory compares ways to run the Connect 4 engine on a player's device.
The target devices are phones and ordinary laptops. The existing application,
server endpoints, and Redis configuration are unchanged.

Read [the comparison report](REPORT.md) for results and the recommendation.
The accepted design and implementation criteria are in the
[browser CPU plan](../../docs/browser-cpu-plan.md).

## Method

- Use the same zero-based move histories and alternate X first.
- Check moves and scores against the repository's sequential SBCL engine.
- Use five fixed positions at depths 2, 4, and 6 for timing.
- Use 45 fixed and seeded positions at depths 2 and 4 for broader correctness checks.
- Start each browser engine in a dedicated worker, so search does not block the page.
- Record module load/initialisation separately. This is a local load measurement,
  not an estimate of download time over a mobile network.
- Warm up each position/depth once, then retain five samples and report their
  median, minimum, and maximum. Main-thread round-trip time includes worker messages.
- Terminate searches that exceed 30 seconds. A timeout or unsupported adapter is
  a missing measurement, not zero latency.
- Record browser and adapter details. Desktop timings do not establish phone
  performance, and software GPU timings do not establish hardware GPU performance.

Depth is measured in plies from the supplied position. Fixed-depth search makes
the engines comparable; a playable version should also have cancellation and a
time budget with iterative deepening. No claim of perfect play is made.

## Shared harness

From the repository root:

```sh
node experiments/browser-ai/serve.mjs 8765
```

The server listens on IPv4 loopback and serves this experiment directory.
Open the loopback address on port 8765 in a browser on the same machine.
Select **Run device test**.
**Save result on workbench** writes the report to the ignored `device-results/`
directory. The server blocks reads of that directory. **Download JSON** saves
a copy through the browser. Compiled Lisp is optional because the run can take
several minutes.

For a phone test on a trusted private network, pass the workbench's LAN IPv4
address as `--host`. Replace the example address with your workbench's address.

```sh
node experiments/browser-ai/serve.mjs 8765 --host 192.168.1.42
```

Open `http://192.168.1.42:8765` on the phone using that same address. Use
**Download JSON** and transfer the file to the workbench. The server rejects
all uploads in this mode, so network requests cannot add to report storage.

For developer-console use, call `connect4Bench.probe()` or
`connect4Bench.benchmark('./cpu/dist/engine.js')`. Other engine paths are
`./lisp/dist/engine.mjs`, `./gpu/cpu.mjs`, and `./gpu/gpu.mjs`.
The latter returns a JSON report. Options include `depths`, `repeats`, and `names`
(fixture names). A secure context and an available adapter are required for GPU
tests. Plain HTTP on a LAN address normally does not satisfy this requirement.
For Tailscale Serve or another HTTPS proxy, start a download-only loopback
listener and point the proxy at it.

```sh
node experiments/browser-ai/serve.mjs 8765 --download-only
```

Open the proxy's HTTPS URL on the phone. This mode disables uploads even
if the proxy forwards a local Host header. Use **Download JSON** after the run.

Each engine exports `search(moves, depth)`, returning `column`, `score`, and
`evaluations`. An optional `init()` supplies engine metadata. The worker accepts
synchronous or asynchronous engines. Engine-specific build instructions live in
their own directories.

### Full GPU alpha-beta comparison

Open the same device page with `?suite=alpha-beta` to compare TypeScript CPU
alpha-beta with `gpu-ab/gpu.mjs`. This is a separate experiment from the first
WebGPU prototype, which generates an exhaustive tree on CPU and evaluates its
leaves on GPU. Earlier phone results do not measure GPU alpha-beta.

The paired test uses the five fixed positions at depths 4, 6, and 8. Both engines
load into separate workers before measurement. Each position gets one warmup
per engine, followed by six samples per engine in alternating AB/BA order.
Only one search runs at a time. Reported elapsed time includes worker messaging,
GPU dispatch, and result readback. Initialization is recorded separately.

Every warmup and measured result must match the sequential SBCL reference:
the column must be identical and the score must be within 0.00005. A mismatch,
unsupported adapter, or runtime limit stops the comparison with an explicit
error. Save partial reports too, as they show which case failed. The default
run retains 180 measured samples. The error field must be absent before those
samples are used to declare a successful comparison.

The GPU engine searches root branches independently. It prunes within each
branch but cannot use a result from one root branch to prune another. Compare
evaluation counts as well as latency; the two engines can perform different
amounts of work while returning the same answer. This experiment measures this
GPU design, not the best possible GPU search implementation.

Regenerate the deeper reference and test the paired harness from the repository
root:

```sh
sbcl --script experiments/browser-ai/native-reference.lisp experiments/browser-ai/alpha-beta-reference-config.lisp > experiments/browser-ai/results/native-alpha-beta.json
node --test experiments/browser-ai/alpha-beta-benchmark.test.mjs
```

### Wider GPU experiment

The `?suite=gpu-frontier` test compares CPU with `gpu-frontier/gpu.mjs` on
empty, midgame, and block positions at every depth from 1 through 10. It uses
four samples per engine per case in alternating AB/BA order, after warmup.
A complete run records 240 samples. The five-position native reference has
50 cases; the phone suite selects three positions to limit run time.

`budget-profile.mjs` reports the largest tested depth whose median move time
fits 100 ms, 250 ms, or 1 second. It separately reports the largest depth for
which every sample fits. These are observed fixed-depth latencies, excluding
initialization. They do not measure iterative-deepening overhead or establish
a hard deadline guarantee. Reaching depth 10 means the test ceiling was
reached, not that the engine cannot search deeper. No budget profile is
produced after a failed or cancelled comparison.

The test retains search diagnostics from the engine alongside timings, so
CPU preparation, GPU task counts, dispatches, and readbacks can be examined.
The original CPU, exhaustive GPU, and seven-branch GPU implementations remain
available as baselines. The new architecture's correctness and hardware
performance must be established before changing the recommendation.

```sh
sbcl --script experiments/browser-ai/native-reference.lisp experiments/browser-ai/frontier-reference-config.lisp > experiments/browser-ai/results/native-frontier.json
node --test experiments/browser-ai/alpha-beta-benchmark.test.mjs experiments/browser-ai/budget-profile.test.mjs
```

Automation with a short response deadline can use
`await connect4Bench.startSession(module)` and await individual
`session.search(moves, depth)` calls. Discard one warm-up, keep five samples,
then call `session.close()`. This is how the final CPU/Lisp worker runs were
collected. Do not run engines concurrently when measuring speed.

Build the Lisp module with `npm ci` and `npm run build` in `lisp/` before using
it. Build the TypeScript CPU module before starting the benchmark server:

```sh
npm --prefix browser ci
npm --prefix experiments/browser-ai/cpu run build
```

Run `node experiments/browser-ai/check-parity.mjs <module-path> <output-json>`
from the repository root to compare an engine with the retained native corpus.
Run `node experiments/browser-ai/summarize.mjs` to validate the retained browser
samples against the native results and regenerate `results/summary.json`.

## Native reference

With SBCL available, run from the repository root:

```sh
sbcl --script experiments/browser-ai/native-reference.lisp > experiments/browser-ai/results/native-sbcl.json
node experiments/browser-ai/make-corpus.mjs
sbcl --script experiments/browser-ai/native-reference.lisp experiments/browser-ai/results/corpus.lisp > experiments/browser-ai/results/native-corpus.json
```

The reference loads the original source files and calls `minimax-a-b`, not the
parallel server entry point. The unused parallel function is readable without
installing lparallel. Native timings include transposition-table clearing and
can be quantised by SBCL's timer; they are chiefly a correctness reference.

The initial native run used SBCL 2.5.2, extracted into a temporary directory from
Debian's package without a system installation. The test browser reports
Chrome 158 on Linux, eight logical processors, and no WebGPU adapter. This is
one test environment, not a representative sample of users' devices.

The report also includes a completed user-run A52s test with a working WebGPU
adapter, retained in `results/phone-a52s.json`. Adapter identity was masked.
`summarize.mjs` validates its 300 search samples as well as the workbench data.

The follow-up `results/phone-a52s-alpha-beta.json` contains 180 paired CPU/GPU
alpha-beta samples at depths 4, 6, and 8. The same summary script checks those
samples and their run order. CPU was faster in every paired case; see the
report for timings and the GPU implementation's limits.

The wider GPU follow-up is saved in `results/phone-a52s-frontier.json`. All
240 samples passed; CPU was faster in all 30 position/depth cases. The summary
script checks those results and recomputes the saved latency profiles. See
`phone-frontier-comparison.html` and the report for the threshold comparison.
