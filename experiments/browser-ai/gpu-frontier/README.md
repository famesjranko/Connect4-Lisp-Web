# WebGPU frontier search

Import [gpu.mjs](gpu.mjs) from a WebGPU-capable secure origin. Call
`await init()` to compile the shader and get the adapter identifiers and
fallback classification. Call `await search(moves, depth)` with a legal
history of zero-based columns, X first, and an integer depth from 1 to 10
in plies. Search initializes WebGPU on demand if it has GPU tasks. It accepts
one search at a time.

The result has `column`, `score`, and `evaluations`. The score is from
the side to play. A finished game returns a null column and a score of
−50,000 for a loss or zero for a draw. Equal scores prefer the first column
in the order 3, 2, 4, 1, 5, 0, 6.

## Search

JavaScript validates the history, then uses the existing TypeScript engine
to search the first legal center-first move to the requested horizon.
That gives the root an exact incumbent score `B`. If it is a forced win
at the horizon, it is already the first possible maximum. Otherwise,
JavaScript expands the other moves to ply 3 or the search horizon,
whichever comes first. JavaScript evaluates wins and draws encountered
during this expansion. Each other position on that frontier becomes one
task. An empty board with depth 3 or more has 294 tasks
(6 root alternatives × 7 replies × 7 continuations).

Each shader invocation searches one subtree using an explicit negamax
stack, with 16 invocations per workgroup. Every task receives the same
incumbent in root perspective. At odd plies WGSL searches with beta
`−B` and returns an upper bound in root perspective on fail-high. At even
plies WGSL searches with alpha `B`. A fail-low can only rule out a root
improvement. The current even frontier is at the horizon. The tasks run
independently after dispatch. An improvement in one task stays local to
that task.

A completed task yields the exact clipped value `max(B, score)` in root
perspective. Above `B` the score is exact. At or below `B`, an upper
bound suffices to set the clipped value to `B`. Both min and max commute
with this clipping, so JavaScript can reduce the shallow tree with the
clipped values and require a strict improvement to replace the incumbent.
This preserves center-first ties. On each readback, JavaScript reduces
twice, substituting `B` and +50,000 respectively for unfinished tasks.
If both reductions select the same move with the same score, the root
answer is proved.

The shader keeps the exact evaluator from
[WebGPU alpha-beta](../gpu-ab/README.md), including all 69 lines,
positional weights, and separately rounded binary32 operations. Integer
score encoding preserves ordering and negation without relying on the
driver to avoid float fusion.

## Work limit and counters

Each dispatch gives a task up to 2,048 stack steps. Unfinished tasks store
their board, stack, and leaf count on the GPU. Searches through depth 6
read status after one dispatch. Deeper searches submit batches of four
dispatches and read back once per batch. Completed tasks return
immediately in later dispatches. If the root result remains unresolved
after 32 dispatches, search rejects with an incomplete search error.
The cap bounds stack work per task to 65,536 steps. Wall time depends on
the adapter, driver, and search position.

| Result field | Meaning |
| --- | --- |
| `cpuEvaluations` | Leaf visits in the first branch and terminal positions in the shallow tree. |
| `gpuEvaluations` | Leaf visits in the shader, including work in unfinished tasks. |
| `evaluations` | Sum of CPU and GPU leaf visits. A heuristic, win, or draw counts as a leaf. |
| `tasks`, `boundedTasks` | Frontier tasks and tasks given the incumbent window. All dispatched tasks get that window. |
| `completedTasks` | Tasks resolved by the last readback. |
| `boundHits` | Completed tasks at or below the incumbent, including exact horizon scores. |
| `frontierCutoffs` | Completed tasks that stopped at the subtree root before scanning every move because of the window. |
| `dispatches`, `readbacks` | GPU dispatches submitted and result buffers mapped. Dispatches include those that encounter completed tasks. |
| `incumbentColumn`, `incumbentScore` | First legal move and its exact root-perspective score. Both are null for a finished game. |

## Validation

Run from the repository root with Node 22 and a Vulkan ICD. Select a
software ICD explicitly for a reproducible software run.

```sh
npm --prefix browser ci
npm --prefix experiments/browser-ai/cpu run build
npm install --prefix experiments/browser-ai/gpu-frontier/.dawn --no-save webgpu@0.4.0
VK_DRIVER_FILES=/path/to/vk_swiftshader_icd.json \
  node --test experiments/browser-ai/gpu-frontier/gpu.test.mjs
```

`CONNECT4_DAWN_MODULE` can name an existing installation's
`webgpu/index.js`. Set `CONNECT4_FRONTIER_REFERENCE` to the JSON output
of the repository's native SBCL runner for the five benchmark positions
at depths 1–10. The suite always checks the stored SBCL corpus at depths
2 and 4. It checks the TypeScript column and binary32 score exactly and
uses the project tolerance of 0.00005 for serialized Lisp scores.

Dawn with SwiftShader 5.0.0 passed all 11 tests. The five benchmark
positions matched the original SBCL moves and scores at depths 1–10.
The 45 corpus positions and one rounding regression matched TypeScript
at depths 1, 2, 4, and 6. Six seeded positions with alternatives that
beat the first branch also matched at depth 8.

| Position | Depth | CPU leaves | GPU leaves | Tasks complete / total | Root cutoffs | Dispatches / readbacks |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Empty | 8 | 10,964 | 62,997 | 294 / 294 | 269 | 4 / 1 |
| Opening | 8 | 4,068 | 53,948 | 294 / 294 | 262 | 4 / 1 |
| Midgame | 8 | 19,381 | 84,458 | 294 / 294 | 242 | 4 / 1 |
| Block | 8 | 15,629 | 26,193 | 240 / 241 | 226 | 4 / 1 |
| Empty | 10 | 171,407 | 425,020 | 275 / 294 | 275 | 8 / 2 |
| Opening | 10 | 44,668 | 491,082 | 195 / 294 | 192 | 4 / 1 |
| Midgame | 10 | 154,160 | 446,430 | 282 / 294 | 258 | 12 / 3 |
| Block | 10 | 313,083 | 85,467 | 212 / 241 | 212 | 4 / 1 |

The Win fixture resolves in one CPU leaf at every tested depth.
On the empty board at depth 8, the incumbent window reduced GPU leaves
from 293,455 to 62,997 compared with the same split and full windows.
The original seven-task experiment evaluated 45,938 GPU leaves there.
Splitting the tree loses pruning across the frontier, and the CPU seed
adds work. These results measure search work on a software adapter.

Without the interval check, the Block fixture at depth 10 still had one
unfinished task after 262,144 steps per task. With the check, the answer
was proved on the first readback while 29 tasks remained open. Other
positions can still exhaust the work limit before the root is proved.

Targeted mutations verified that the tests detect omitting the incumbent
window, replacing the first move on a tie, waiting for all tasks,
accepting only one interval endpoint, and skipping binary32 product
rounding.
