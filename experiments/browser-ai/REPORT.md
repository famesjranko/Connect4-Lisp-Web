# Browser engine comparison

Use the TypeScript engine in a Web Worker for the next playable browser version.
It preserves the tested search results, has a small download, and already runs
the depth-six cases quickly. Keep the Lisp implementation as the reference for
future changes to the heuristic.

This is a prototype decision for phones and ordinary laptops. The measurements
come from one desktop Linux Chromium environment and a user-run Samsung Galaxy
A52s test. Safari, Firefox, and other physical devices remain untested. The next
release decision needs broader device checks and a search time budget.

The follow-up A52s comparison also supports this recommendation. The `gpu-ab/`
prototype performs move generation, terminal checks, heuristic evaluation,
and alpha-beta pruning in WGSL. CPU alpha-beta was faster in all 15 paired
cases at depths 4, 6, and 8. This is evidence about the tested GPU design,
not a proof that every possible GPU implementation would be slower.

## A52s wider GPU follow-up

The wider GPU design was tested at 2026-11-29T02:27:33.862Z. All 240 samples
matched the native references: three positions, depths 1–10, four samples per
engine and case, in alternating AB/BA order. CPU had the lower median in all
30 cases. Timings include the hybrid engine's CPU seed, frontier preparation,
GPU dispatches, readbacks, and worker messages.

| Position | CPU depth 8 | Wider GPU depth 8 | CPU depth 10 | Wider GPU depth 10 |
| --- | ---: | ---: | ---: | ---: |
| Empty | 55.7 ms | 533.8 ms | 681.4 ms | 3,476.5 ms |
| Midgame | 116.1 ms | 805.9 ms | 555.1 ms | 4,563.5 ms |
| Block | 85.3 ms | 822.5 ms | 979.7 ms | 2,152.0 ms |

The largest tested depths for which **every recorded sample** fit the
threshold were:

| Threshold | Empty CPU / GPU | Midgame CPU / GPU | Block CPU / GPU |
| --- | ---: | ---: | ---: |
| 100 ms | 8 / 6 | 7 / 6 | 8 / 6 |
| 250 ms | 9 / 7 | 9 / 6 | 8 / 6 |
| 1 second | 10 / 8 | 10 / 8 | 9 / 8 |

Using medians instead, Block CPU reaches depth 10 within one second; one
sample took 1,003 ms. Depth 10 is the test ceiling. These measurements exclude
initialization and iterative-deepening overhead and do not guarantee deadlines.

The previous seven-task GPU's depth-eight medians were 1,849.5, 5,200.2, and
2,575.4 ms for these positions. The wider design's medians were about 3.1–6.5
times lower. Those are separate runs, not an interleaved comparison between
the two GPU designs. The paired CPU comparison above is the stronger evidence
for the next implementation decision. Adapter identifiers remain masked and
the fallback flag is false; the specific GPU and driver remain unverified.

The wider design improves observed GPU latency but still does not justify
using it for this phone game. Continue with CPU alpha-beta in a Web Worker.
Laptop measurements remain pending; they should not be inferred from this run.

Raw data: `results/phone-a52s-frontier.json`. The summary script rechecks all
samples, timing statistics, alternating order, and saved budget profiles.
`phone-frontier-comparison.html` shows the threshold comparison.

## A52s full GPU alpha-beta follow-up

The run started at 2026-11-29T02:08:42.644Z. All 180 measured moves and scores
matched the sequential SBCL references. Each position/depth had one warmup
per engine followed by six samples per engine in alternating AB/BA order.
The following medians include worker messages, dispatch, and result readback.

| Depth-eight position | TypeScript CPU | GPU alpha-beta | GPU / CPU time |
| --- | ---: | ---: | ---: |
| Empty | 83.7 ms | 1,849.5 ms | 22.1× |
| Opening | 53.6 ms | 1,029.2 ms | 19.2× |
| Midgame | 114.0 ms | 5,200.2 ms | 45.6× |
| Win | 11.0 ms | 1,028.5 ms | 93.9× |
| Block | 85.4 ms | 2,575.4 ms | 30.2× |

Initialization took 50.1 ms for CPU and 322.0 ms for GPU, including worker
startup. These local-load values are excluded from move timings.
Adapter identity was masked and its fallback flag was false. No specific
GPU model or driver is established by this report.

The shader launches seven independent root branches. It shares no pruning
bounds between them, visits more leaves than sequential CPU search, and
uses integer operations to preserve Lisp's exact floating-point results.
Long searches also require multiple dispatch/readback rounds. These are
design costs; this run does not isolate how much each contributes.

CPU timings differed from the earlier phone run. Use the paired timings here
for this comparison; the evidence does not establish why timings changed.
The browser-worker CPU engine remains the next playable version to build.
A wider GPU frontier or shared pruning bounds would be a new experiment.

Raw data: `results/phone-a52s-alpha-beta.json`. `summarize.mjs` verifies every
sample, the medians and ranges, and the alternating run order. The depth-eight
chart is `phone-alpha-beta-comparison.html`.

## What was built

- `cpu/`: TypeScript rules, heuristic, and sequential alpha-beta search. It
  reuses a mutable board during search and omits the original transposition table.
- `lisp/`: JSCL compilation of the original Common Lisp source, with adapters
  for unsupported structures, hashing, single-float arithmetic, and table clearing.
  It retains the sequential search and transposition table.
- `gpu/`: CPU tree construction, WGSL leaf evaluation, and CPU reduction. A
  second CPU engine performs the same exhaustive search as a control.

These are engine prototypes, not replacements for the existing application.
The themes, server, Redis setup, and deployment remain unchanged.

## Workbench results

Median move latency in milliseconds at depth six, including worker messages:

| Position | TypeScript CPU | Compiled Lisp CPU | Exhaustive CPU control |
| --- | ---: | ---: | ---: |
| Empty | 4.4 | 3,302.1 | 214.2 |
| Opening | 3.7 | 2,925.5 | 216.7 |
| Midgame | 6.2 | 6,871.9 | 212.9 |
| Immediate win | 1.2 | 492.2 | 136.2 |
| Forced block | 3.3 | 3,249.4 | 140.9 |

The final TypeScript and Lisp runs used the same harness and browser, a fresh
worker per engine, one warm-up per position/depth, and five measured samples.
Each search RPC was collected separately to stay below the automation tool's
15-second response limit. The exhaustive control used the same warm-up and
sample counts in an earlier run. All raw samples are in `results/`.

These compare the implementations as delivered, not language execution speed
in isolation. The TypeScript port does less allocation and uses a different
board representation. JSCL includes a general Lisp runtime and creates a new
million-slot cache per search because its `FILL` does not clear this table.
The observed gap does not establish a limit for every Lisp compiler or Wasm
implementation. Worker results also differed from the earlier main-thread
smoke tests; use these final worker measurements for this decision.

Local worker startup and module loading took 15.6 ms for TypeScript and
543.8 ms for Lisp in the final runs. These are single local measurements,
not mobile download estimates. Engine asset sizes, excluding shared UI and
worker glue, were:

| Prototype | Raw bytes | Gzip level 9 bytes |
| --- | ---: | ---: |
| TypeScript | 6,046 | 1,913 |
| JSCL | 2,737,303 | 370,613 |
| WebGPU modules and shader | 15,566 | 5,328 |

An exploratory TypeScript run at depths eight and ten on the empty and midgame
positions took about 45–73 ms and 607–642 ms respectively. Those deeper cases
were not part of the cross-engine parity suite. They show why a playable
version should choose moves within a time budget instead of promising a fixed
depth on every device.

## A52s phone results

The user completed the same fixture suite on the A52s through a private HTTPS
endpoint, including the optional Lisp engine. One report contains all four
engines. Each case has one warm-up and five measured samples, including worker
messages. All 300 samples matched the native reference moves and scores within
the stated tolerance. The raw report is `results/phone-a52s.json`.

Median depth-six latency in milliseconds:

| Position | TypeScript CPU | WebGPU | Exhaustive CPU control | Compiled Lisp CPU |
| --- | ---: | ---: | ---: | ---: |
| Empty | 4.7 | 66.7 | 221.4 | 1,176.2 |
| Opening | 4.0 | 99.1 | 224.7 | 979.2 |
| Midgame | 6.2 | 97.0 | 219.5 | 2,071.6 |
| Immediate win | 1.1 | 59.6 | 142.4 | 188.9 |
| Forced block | 3.3 | 61.4 | 146.7 | 1,023.7 |

WebGPU was about 2.3–3.3 times faster than its equivalent exhaustive CPU control
at depth six. It was still about 14–54 times slower than the TypeScript
alpha-beta implementation. This supports using pruning on the CPU for the game
as built; it does not show that every possible GPU search would lose.

The phone exposed a WebGPU adapter and reported `isFallbackAdapter: false`,
but hid vendor, device, architecture, and description. These are real-device
WebGPU measurements; the adapter's hardware identity is not independently
verified. The reported browser user agent is privacy-reduced and does not
establish the actual Android version or browser brand. No battery or thermal
measurements were collected, and the fixed engine order can affect later runs.
The phone's Lisp results were faster than the workbench's, illustrating why
absolute timings should not be extrapolated across runtimes and devices.

The connection failure was resolved when the user corrected Android Tailscale
app split tunneling. Both routing to the Tailscale IP and hostname resolution
had failed from the browsers. Browser Secure DNS changes did not resolve it.
After collecting the result, the temporary port-8445 Tailscale Serve endpoint
and port-8765 test server were stopped. Existing endpoints were preserved.

## What the GPU test establishes

The workbench browser returned no WebGPU adapter. Its missing results are recorded as
an error, not as zero latency or a performance failure.

The GPU experiment separately ran the actual shader through Dawn 0.6.2 and
SwiftShader 5.0.0. Its 15 fixture/depth combinations matched the CPU control
and a Lisp exhaustive oracle exactly. The experiment README records the
software-renderer timings. They establish a working compute path; they cannot
predict hardware GPU speed, phone energy use, or browser compatibility.

The design trades pruning for batches. On the empty board at depth six, the
TypeScript search evaluates 1,221 positions, the Lisp search 828, and the GPU
design 117,649. The GPU also requires CPU tree construction, upload, readback,
and reduction. Its CPU control is useful for isolating the cost of GPU leaf
evaluation, but it is not a substitute for comparing against alpha-beta.

The phone run provides no reason to require WebGPU for the next playable
version. Further device runs could inform a later GPU redesign; they would not
remove the need for a CPU fallback on the target devices.

## Correctness and an existing server discrepancy

- The integrated suites passed: 29 TypeScript, 26 Lisp, and 24 GPU CPU-control tests.
- All 225 retained browser timing samples matched the original sequential
  Lisp reference on chosen column and score within 0.00005. The decimal native
  output limits comparison precision; the ports explicitly reproduce binary32
  arithmetic rather than accepting large score changes.
- Each of the three CPU paths matched 90 searches over 45 fixed and seeded
  positions. TypeScript and JSCL also matched 90 static evaluations each.
- The parity checker rejected a deliberately broken engine returning NaN
  for every score. Individual experiment notes describe their mutation checks.

The separate project-mode Lisp benchmark found different results from the
existing parallel root search: column 4 / score 2 on empty at depths four and
six, and column 4 / score 12 on opening at depth four. Sequential Lisp and the
exhaustive oracle chose column 3, with scores 1, 1, and 6.7300004959106445.
Reproduction commands are in `gpu/README.md`. This is an existing correctness
finding, not a browser-port regression. Its cause is not established by this
experiment, and the production search has not been changed. Do not use that
parallel path as the correctness oracle until the discrepancy is resolved.

## Next implementation

Connect the existing UI to the TypeScript worker. Add iterative deepening,
cancel/reset handling, and a modest per-move time budget. Keep the last fully
completed search result and limit cache memory if a cache is added. Test real
additional phones and ordinary laptops, including Safari and Firefox, before choosing
difficulty labels. Retain the current Lisp server as a separate runnable version.

JSCL remains a viable source-preservation experiment, especially at shallow
depths, but this build is a poor default for the target devices. WebAssembly
and other Common Lisp compilers were not benchmarked; no result here rules
them out. They are not needed to establish a viable static-hosted prototype.
