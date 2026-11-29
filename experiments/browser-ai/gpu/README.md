# Connect Four WebGPU compute experiment

`gpu.mjs` exports `async init()` and `async search(moves, depth)`.
`cpu.mjs` exports the same search as a synchronous function, with no WebGPU
dependency. Both searches return `{ column, score, evaluations }`.

- Columns are zero-based. Pass a legal move history with X playing first.
  Depth is an integer from 1 to 6, in plies from the supplied position.
- Scores are from the side to play. A completed game has a null column and a
  terminal score. Ties between moves follow the project's center-first order.
- The evaluation count includes cutoff leaves, wins, losses, and draws. Only
  cutoff leaves that need the heuristic are sent to the shader.

`init()` compiles the pipeline and returns the adapter's reported identifiers,
fallback flag, and classification. Search initializes the pipeline on demand
if needed. The module supports one in-flight search and rejects overlapping
calls. Initialization and device errors surface as rejected promises. Reload
the module in a fresh page after device loss.

The adapter classification is `software` when the identifiers name a known
software renderer, `fallback` when the browser explicitly reports a fallback,
and `unverified` otherwise. Browsers may mask adapter details. Verify the
renderer separately before interpreting a result as a hardware measurement.

## How the search works

Both paths build the same exhaustive tree on the CPU. The tree stops at a
win, draw, or depth limit. On the WebGPU path, each compute invocation scores
one nonterminal leaf's line totals and positional strategy. JavaScript starts
the dispatch, reads back the integer totals, applies the defensive weight,
and reduces the tree in negamax order. The CPU reference scores the same
leaves in JavaScript and uses the same reduction.

The full evaluator comes from [the board code](../../../src/connect-4.lisp)
and [the heuristic](../../../src/heuristic.lisp) at
`7e22859bdb0a4d5345ead004cfddec867ff683ad`. It includes all 69 winning lines,
playable and deferred threats, the blocked-line rule, the positional strategy
templates, and the side-to-move defensive weight. The code follows
`line-score`'s executable two-piece value of 3. The shader computes integers,
and the shared JavaScript scoring rounds each operation to binary32 to match
the Lisp single floats. Expected CPU and WebGPU tolerance is zero. For
comparison to a decimal score in the Lisp CSV, parse it and apply
`Math.fround` before comparing.

This search omits alpha-beta pruning and transposition-table reuse. The
parallel shader does not have to wait for bounds from another branch. In
exchange, it can evaluate many more leaves than
[the project's search](../../../src/minimax.lisp). Depth 6 limits a batch to
117,649 heuristic inputs, 1,839 workgroups, 7.2 MiB of GPU buffers, and at most
4.2 MiB of JavaScript tree and leaf arrays. The GPU buffers are allocated once.
Tree building and reduction run on the calling JavaScript thread.

## Run the comparisons

1. Serve the repository root through a WebGPU-capable secure origin. For
   example, serve the files with `python3 -m http.server --bind 0.0.0.0 8765`
   behind a trusted HTTPS preview or reverse proxy. Plain HTTP on a LAN
   address does not provide a secure context. Serve `.mjs` with a JavaScript
   MIME type.
2. Open the served origin in your test browser. In its console or your harness,
   run:

   ```js
   const { benchmark } = await import("/experiments/browser-ai/gpu/benchmark.mjs");
   const result = await benchmark({ rounds: 5 });
   console.log(result.adapter, result.gpuError, result.gpuInitMs);
   console.table(result.rows);
   ```

   This checks all five fixtures at depths 2, 4, and 6. Each row reports the
   CPU result and the median latencies after one warm-up. WebGPU timings
   include tree building, buffer upload, dispatch, copy, mapping, readback,
   and reduction. The first call in a fresh page reports initialization
   separately. The benchmark reports an error and leaves unavailable WebGPU
   timings null. Run on an idle machine with the page in the foreground.
3. Run the Lisp baseline on the same machine with SBCL and an ASDF-visible
   `lparallel` installation:

   ```sh
   sbcl --script experiments/browser-ai/gpu/project-benchmark.lisp 5 4 project
   sbcl --script experiments/browser-ai/gpu/project-benchmark.lisp 5 4 serial
   ```

   The arguments set the number of samples, worker count, and search mode.
   `project` follows the service's search selection: serial alpha-beta with a
   transposition table at depth 2, parallel root alpha-beta at depths 4 and 6.
   `serial` runs the project's serial alpha-beta at every depth. Measurements
   include move replay and per-search table allocation and exclude HTTP,
   Redis, game policy, and Lisp process startup. Join the CSV to the browser
   rows by fixture and depth.

Compare the two browser columns for the cost of moving the same exhaustive
leaf evaluation to WebGPU. Use Lisp latency and evaluation counts to compare
complete search approaches. In particular, check the selected column and score
before comparing latency. The parallel project search returned column 4 and
score 2 on empty at depths 4 and 6, and column 4 and score 12 on opening at
depth 4. The serial project search, Lisp exhaustive oracle, CPU reference,
and WebGPU path agreed on column 3 in those cases, with scores 1, 1, and
6.7300004959106445 respectively.

## Software validation run

These are ranges across the five fixture medians, in milliseconds, from one
Linux host. Each median used five timed runs. The WebGPU path ran through
Dawn 0.6.2 in Node 22.23.3 with SwiftShader 5.0.0, a software renderer.
The Lisp baselines used SBCL 2.5.2 and four workers in project mode.

| Depth | JS CPU | WebGPU on SwiftShader | Project Lisp | Serial Lisp |
| ---: | ---: | ---: | ---: | ---: |
| 2 | 0.12–0.15 | 0.46–0.65 | 4–8 | 4 |
| 4 | 4.78–6.19 | 4.10–6.42 | 20–28 | 4 |
| 6 | 178.57–310.03 | 168.37–291.30 | 24–104 | 4–32 |

WebGPU initialization took 53.7 ms in this run. The move, score, and count
agreed with the exhaustive Lisp oracle in all 15 cases. Browser hardware
performance remains unmeasured.

## Verify without a browser

```sh
node --test experiments/browser-ai/gpu/cpu.test.mjs
sbcl --script experiments/browser-ai/gpu/project-benchmark.lisp 1 4 oracle
```

The second command reproduces the reference fixture results via exhaustive
negamax using the unchanged Lisp board and static evaluator.

The pipeline follows the [WebGPU specification](https://www.w3.org/TR/webgpu/)
and the shader uses [WGSL](https://www.w3.org/TR/WGSL/).
