# Connect Four browser CPU prototype

The checked-in `dist/` directory contains ES modules with no runtime dependencies. Copy it as a unit to a static host or import the engine directly from this directory. Use Node 22 for the build and local checks.

```sh
npm ci
npm run build
npm test
npm run bench
```

```js
import { evaluate, search } from "./dist/engine.js";

const moves = [3, 2, 3, 4];
const scoreForX = evaluate(moves, "x");
const { column, score, evaluations } = search(moves, 4);

const worker = new Worker(new URL("./dist/worker.js", import.meta.url), { type: "module" });
worker.addEventListener("message", ({ data }) => console.log(data));
worker.postMessage({ id: 1, moves, depth: 4 });
```

Moves alternate starting with X and use columns 0 through 6. Both functions throw on malformed histories, moves into full columns, and moves after a win or draw. `evaluate` scores the position from the supplied player's perspective. `search` scores from the next player's perspective and counts terminal and horizon evaluations. Depth is a nonnegative safe integer in plies from the supplied position. A finished game or depth zero returns `column: null` and one evaluation. The worker echoes `id` with the search result or an `error` string.

## Comparison with Lisp

- The board uses the same 69 lines and move order `3, 2, 4, 1, 5, 0, 6`. A strict score improvement replaces the current choice, so the first move in that order wins a tie. Terminal wins and losses score ±50,000 at any depth. The horizon uses the side-to-move heuristic before negating the result for its parent.
- The port follows the Lisp heuristic code where its comments differ. A playable unblocked pair scores 3, a single scores 0, and unblocked triples score 97 or 9 depending on playability. The weighted side is the player being evaluated. Strategy changes at a parity advantage of four or more. The heuristic is asymmetric.
- The port rounds the weight and each mixed integer and single-float operation with `Math.fround` to reproduce the default SBCL arithmetic. Plain JavaScript double arithmetic changes scores and can change the order of close scores. A Lisp compiler or GPU kernel that changes literal precision, fuses operations, or changes rounding could diverge.
- The port uses one sequential alpha-beta search without a transposition table. The Lisp reference uses a randomized Zobrist transposition table even in its sequential search. The service dispatches to a parallel root search at depth 4 and above. Search counts and timings include those algorithm differences. Treat parity as observed for the cases below.

I compared the port with SBCL 2.5.2 using the repository's `static` and sequential `minimax-a-b` functions. All 15 shared search cases matched exactly for column and numeric score. A separate seeded sample of 100 legal histories yielded 200 matching static evaluations and 400 matching search results at depths 1, 2, 4, and 6. All 29 tests passed, and each failed under at least one deliberate change in a temporary copy. The worker test exercises the message handler with a Node shim.

## Fixture benchmark

Node 22.23.3 on Linux x64, Intel Core i7-7700 at 3.60 GHz, with 10 warmup searches and 30 timed searches per case. Latency is for an in-process call including history replay. Browser startup, worker messaging, and GPU data transfer require separate measurement.

| Fixture | Depth | Column | Score | TS evaluations | Lisp evaluations | TS median (ms) | TS p95 (ms) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| empty | 2 | 3 | 0 | 13 | 13 | 0.051 | 0.074 |
| empty | 4 | 3 | 1 | 120 | 105 | 0.539 | 0.603 |
| empty | 6 | 3 | 1 | 1,221 | 828 | 4.885 | 5.386 |
| opening | 2 | 2 | 4.7300004959106445 | 20 | 20 | 0.072 | 0.089 |
| opening | 4 | 3 | 6.7300004959106445 | 132 | 119 | 0.565 | 0.674 |
| opening | 6 | 3 | 18.920001983642578 | 1,085 | 655 | 4.946 | 6.612 |
| midgame | 2 | 3 | 4.190000534057617 | 13 | 13 | 0.077 | 0.092 |
| midgame | 4 | 3 | 7.190000534057617 | 166 | 151 | 0.730 | 1.158 |
| midgame | 6 | 3 | 10.190000534057617 | 2,071 | 1,499 | 6.658 | 9.174 |
| win | 2 | 3 | 50,000 | 7 | 7 | 0.042 | 0.051 |
| win | 4 | 3 | 50,000 | 43 | 28 | 0.234 | 0.288 |
| win | 6 | 3 | 50,000 | 295 | 105 | 1.310 | 1.507 |
| block | 2 | 3 | 5.7300004959106445 | 13 | 13 | 0.035 | 0.058 |
| block | 4 | 3 | 9.460000991821289 | 85 | 85 | 0.343 | 0.396 |
| block | 6 | 3 | 9.920001983642578 | 964 | 771 | 4.052 | 5.760 |

Give `npm run bench -- 100` a sample count to repeat the timings with more iterations. For a browser comparison, run the same histories on the same device and report end-to-end latency alongside the evaluation count. The counts show how much search each implementation actually performed.
