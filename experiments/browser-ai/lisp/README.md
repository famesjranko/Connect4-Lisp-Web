# Connect4 in the browser with JSCL

This experiment compiles the repository's Common Lisp board, heuristic, and
sequential alpha-beta search to JavaScript with JSCL. Its entry point is
`dist/engine.mjs`, a self-contained ES module that also loads in a module Web
Worker.

## Build and run

From this directory, with Node and npm available:

```sh
npm ci
npm run build
npm test
npm run benchmark
```

```js
import { search, evaluate } from "./dist/engine.mjs";

search([3, 2, 3, 4], 4);
// { column: 3, score: 6.7300004959106445, evaluations: 119 }

evaluate([3, 2, 3, 4], "o");
// -5
```

Histories contain zero-based columns and alternate players, with X moving first.
Search scores are from the perspective of the side to move. A terminal position
or a depth of zero returns a null column. Depth is a non-negative safe integer.
Search blocks the calling thread for its duration. The evaluation count measures
terminal and heuristic evaluations during that search. Both functions reject
illegal histories, including moves played after a win.

## Compatibility

- The build reads the existing sources and writes the transformed Lisp to
  `dist/connect4.lisp` before running JSCL's `compile-file`.
- JSCL supports the board's multidimensional arrays, multiple values, dynamic
  bindings, and the loop forms used by the engine. This version failed to
  compile the transposition-table `defstruct`, even after removing slot type
  annotations. The build supplies a vector with the same fields and accessors.
- On the 64-bit SBCL server, the original 62-bit hash fits in a fixnum. JSCL's
  `ASH` and `LOGXOR` use 32-bit JavaScript operations. The build uses seeded
  Zobrist keys with two 26-bit lanes packed into an exact JavaScript integer.
  It keeps the original million-slot table and its depth and bound rules.
  This JSCL release's `FILL` leaves the table unchanged, so each search creates
  a fresh table. A different Zobrist key set can change table collisions and
  therefore evaluation counts.
- SBCL reads the heuristic weight `1.91000008` as a single float. The build
  applies `Math.fround` at the corresponding operations to reproduce that
  rounding. The original heuristic terms, coefficients, and board templates
  are retained.
- The browser uses `minimax-a-b` at every depth. The build omits the
  `lparallel` root function. The server's tactical shortcuts and move
  diagnostics are outside the search API.
- The bundle includes the full JSCL runtime. Its startup emits JSCL diagnostics.
  Chromium passed the fixture suite with `script-src 'self'` and also loaded
  the module in a Web Worker. Browser testing covered Chromium only.

## Verification and measurements

All 15 fixture searches matched the original sequential SBCL engine's columns
and scores, and both sides' static scores matched on all five boards. The
evaluation counts also matched that SBCL run. The native test loads the
original Lisp forms and skips the parallel root definition. Run it from this
directory with SBCL on the path.

```sh
sbcl --script native-reference.lisp <<'EOF_NATIVE'
((empty ()) (opening (3 2 3 4)) (midgame (3 2 4 3 2 4 1 5))
 (win (0 6 1 6 2 5)) (block (6 0 6 1 5 2)))
EOF_NATIVE
```

The test suite also covers terminal and invalid histories and runs a shallow
search again after a deeper search. Temporarily reusing the existing table
made that regression test fail with score −1 and zero evaluations. The correct
result is score −7 and 19 evaluations.

The unminified `engine.mjs` is **2,737,303 bytes**, or **370,874 bytes** with
gzip level 9. Node v22.23.3 on Linux x64 took about 371 ms to import and
initialize it. Node search times below are medians of three calls after one
depth-four warm-up. Chromium 158 times are single smoke-test calls in the T3
browser, with fixture and depth order as listed.

| Fixture | Node d2 / d4 / d6 (ms) | Chromium d2 / d4 / d6 (ms) | d6 column / score / evaluations |
| --- | ---: | ---: | --- |
| Empty | 26 / 185 / 1306 | 50 / 144 / 757 | 3 / 1 / 828 |
| Opening | 36 / 186 / 1109 | 23 / 109 / 580 | 3 / 18.920001983642578 / 655 |
| Midgame | 41 / 474 / 2539 | 22 / 140 / 1245 | 3 / 10.190000534057617 / 1499 |
| Win | 20 / 71 / 240 | 9 / 37 / 126 | 3 / 50000 / 105 |
| Block | 21 / 141 / 1380 | 25 / 80 / 632 | 3 / 9.920001983642578 / 771 |

## Versions and sources

- JSCL `0.9.0-alpha.0` is the only npm dependency and is pinned by the lockfile.
  The build copies its license to `dist/JSCL-COPYING`. The package declares
  GPL-3.0. The runtime prelude carries a permissive notice, which the bundle
  preserves with the rest of the runtime. [Pinned JSCL source and license](https://github.com/jscl-project/jscl/tree/228857f4552a404a203407778dee1308efa84314) · [Official npm tarball](https://registry.npmjs.org/jscl/-/jscl-0.9.0-alpha.0.tgz)
- The reference used SBCL 2.5.2.debian from Debian package `2:2.5.2-1` for
  amd64. It was unpacked under `dist/` for the reference check. The package
  lists the core as public domain with component-specific licenses in
  `usr/share/doc/sbcl/copyright`. [SBCL release source](https://github.com/sbcl/sbcl/tree/sbcl-2.5.2) · [Debian package](https://deb.debian.org/debian/pool/main/s/sbcl/sbcl_2.5.2-1_amd64.deb)
