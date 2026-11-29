# WebGPU alpha-beta search

Import `gpu.mjs` from a WebGPU-capable secure origin. `await init()` compiles
the shader and returns the adapter's reported identifiers, fallback flag, and
classification. `await search(moves, depth)` returns
`{ column, score, evaluations }`. Search initializes WebGPU on demand for an
unfinished game. It accepts one search at a time.

Pass a legal move history with zero-based columns and X playing first.
Search accepts integer depths from 1 to 8 in plies from that position.
The score is from the side to play. A completed game returns a null column
and a score of −50,000 for a loss or zero for a draw. The evaluation count
includes heuristic leaves, wins, losses, and draws.

## Search and limits

JavaScript validates and packs the move history into seven columns. On an
unfinished board, each shader invocation handles one root column, skips it
if full, and searches its subtree with a full alpha-beta window. The shader
generates moves, plays and undoes them, checks wins and draws, evaluates the
heuristic, and propagates scores on an explicit negamax stack. JavaScript
reads back the branch scores and picks the first maximum in the order
3, 2, 4, 1, 5, 0, 6.

The independent root windows let the branches run concurrently. Each branch
prunes below its root. Bounds stay within that branch, so the GPU can visit
more leaves than the sequential TypeScript engine, which carries its best
score forward to later root moves. This design launches seven invocations
and uses no transposition table.

Each dispatch allows 8,192 stack steps per branch. An unfinished invocation
saves its board, stack, and leaf count in GPU memory. The host checks status
after each dispatch and resumes any unfinished branch. Search rejects after
32 dispatches (262,144 steps per branch) if any branch remains unfinished.
The budget limits shader work. Wall time depends on the adapter and driver.
WebGPU errors and device loss also reject the search.

The heuristic uses the same 69 lines and positional weights as the CPU.
To avoid differences from shader float fusion, the shader models the CPU's
three binary32 operations in integer arithmetic with round-to-nearest,
ties-to-even. It uses fractions in units of 2⁻²³, which cover the current
weight (1.9100000858306885) and integer heuristic terms exactly before
rounding. Changing the evaluation formula or weight requires checking those
bounds again. The shader compares signed magnitudes of binary32 bit patterns.
JavaScript decodes the winning score. Exact CPU move and score parity is
expected for completed searches.

## Validation

Run from the repository root with Node 22.18 or newer and a Vulkan ICD.
Select a software ICD explicitly for a reproducible software run.

```sh
npm --prefix browser ci
npm --prefix experiments/browser-ai/cpu run build
npm install --prefix experiments/browser-ai/gpu-ab/.dawn --no-save webgpu@0.4.0
VK_DRIVER_FILES=/path/to/vk_swiftshader_icd.json \
  node --test experiments/browser-ai/gpu-ab/gpu.test.mjs
```

Dawn via SwiftShader 5.0.0 matched the sequential TypeScript column and
binary32 score in all five benchmark positions at depths 1–8 and all 40
seeded positions at depths 1 and 4. In the five benchmark positions, GPU
evaluation counts matched the sum of CPU counts for separate full-window
searches of the legal root children.

| Depth 8 position | Column | Score | Sequential CPU leaves | WebGPU leaves |
| --- | ---: | ---: | ---: | ---: |
| Empty | 3 | 0 | 15,353 | 45,938 |
| Opening | 3 | 33.380001068115234 | 8,312 | 36,573 |
| Midgame | 3 | −19.270000457763672 | 26,030 | 88,817 |
| Win | 3 | 50,000 | 2,041 | 26,525 |
| Block | 3 | 11.190000534057617 | 15,618 | 25,841 |

These are correctness results from a software adapter. The browser A/B
comparison measures end-to-end search, including history replay, dispatch,
and readback. Record initialization separately and verify the actual
adapter when interpreting timing. One root invocation per column gives
limited parallelism even on a hardware GPU.
