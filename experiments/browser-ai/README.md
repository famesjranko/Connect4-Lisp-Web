# Browser engine experiment

This directory compares ways to run the Connect 4 engine on a player's device.
The target devices are phones and ordinary laptops. The existing application,
server endpoints, and Redis configuration are unchanged.

Read [the comparison report](REPORT.md) for results and the recommendation.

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

The server serves only this experiment directory. Open it in a test browser,
then use the Run device test button. Save result on workbench sends the report
to this server; Download JSON keeps a copy on the device. Submitted reports
go into the ignored `device-results/` directory and are not served as files.
Compiled Lisp is optional because the run can take several minutes.

For developer-console use, call `connect4Bench.probe()` or
`connect4Bench.benchmark('./cpu/dist/engine.js')`. Other engine paths are
`./lisp/dist/engine.mjs`, `./gpu/cpu.mjs`, and `./gpu/gpu.mjs`.
The latter returns a JSON report. Options include `depths`, `repeats`, and `names`
(fixture names). A secure context and an available adapter are required for GPU
tests. Plain HTTP on a LAN address normally does not satisfy this requirement;
use an HTTPS test host or a local browser tunnel for a hardware test.

Each engine exports `search(moves, depth)`, returning `column`, `score`, and
`evaluations`. An optional `init()` supplies engine metadata. The worker accepts
synchronous or asynchronous engines. Engine-specific build instructions live in
their own directories.

Automation with a short response deadline can use
`await connect4Bench.startSession(module)` and await individual
`session.search(moves, depth)` calls. Discard one warm-up, keep five samples,
then call `session.close()`. This is how the final CPU/Lisp worker runs were
collected. Do not run engines concurrently when measuring speed.

Build the Lisp module with `npm ci` and `npm run build` in `lisp/` before using
it. The TypeScript build output is checked in; rebuild with those commands in
`cpu/` after changing its source.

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
