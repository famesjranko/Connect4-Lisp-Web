# Browser CPU game decision and historical implementation plan

This is the original plan for phones and ordinary laptops, dated 2026-11-29.
The shipped browser game uses the TypeScript CPU engine in a dedicated
worker. The plan below records the proposed settings and the evidence for
the engine choice. For current depth and time settings, tactical shortcuts,
deployment, and device coverage, see the [browser game README](../browser/README.md).

## Decision

Build the next playable version with TypeScript sequential alpha-beta search
in one dedicated Web Worker. Serve the game as static HTML, CSS, and JavaScript.
Keep it in this repository; a new repository is not required.

Use the tested [CPU prototype](../experiments/browser-ai/cpu/README.md) as the
starting point. Preserve the heuristic, single-float rounding, center-first
move order, and tie behaviour. Keep the original sequential Lisp engine as
the correctness reference. Do not introduce a transposition table in the
first playable version.

The browser version needs no game API, Redis, server-side search, game slots,
or heartbeats. Hosting costs are for static delivery, rather than computation
per move. A hosting provider and deployment are separate decisions.

Do not ship WebGPU or the compiled Lisp runtime in this version. Retain the
experiments for reference. Additional GPU optimization is outside this plan.

## Evidence and limits

The [benchmark report](../experiments/browser-ai/REPORT.md) records the methods,
raw-data locations, and limitations. On the user-reported Samsung Galaxy A52s:

- CPU beat the seven-branch GPU alpha-beta prototype in all 15 paired cases.
  All 180 measured results matched the sequential Lisp reference.
- CPU beat the wider, bounded GPU search in all 30 paired cases through depth
  ten. All 240 measured results matched the reference.
- In the wider-search comparison, every CPU sample fit 100 ms through depths
  7–8 across the three positions. GPU reached depth 6 under that criterion.
- At 250 ms, CPU reached depths 8–9; GPU reached depths 6–7.

These are fixed-depth measurements from a small position set, not guarantees
for every board. They exclude iterative-deepening overhead. The phone's GPU
identity was masked. Ordinary laptop hardware, Safari, and Firefox still need
acceptance checks. Deeper search is not a claim of perfect play.

## Application design

```text
Static host
  └─ game HTML, theme assets, compiled JavaScript
       ├─ main thread: input, move history, game state, rendering
       └─ module worker: bounded CPU search on a position snapshot
```

### Game state and rules

Use one canonical legal move history, with columns 0–6 and X moving first.
The main-thread controller owns the active game and commits moves. A small
shared rules module supplies replay, legal moves, next player, win, and draw
results to both the controller and search engine. Derive the displayed board
from that history. Do not maintain separate rule implementations in the UI.

Distinguish player turn, computer turn, finished game, and recoverable error.
Allow one search at a time. Disable board input during the computer turn.
Keep New Game and cancellation responsive. Preserve AI-first play, keyboard
controls, and the current theme system. In-memory state is sufficient for the
first release; saved games and cross-device sessions are not required.

### Worker contract and cancellation

Each request carries a request ID, game revision, move-history snapshot,
maximum depth, and time budget. A result carries the same IDs, chosen column,
score, completed depth, evaluation count, elapsed time, and completion reason.
Report validation failures and worker failures explicitly.

Apply a result only if its request ID and game revision still match the active
computer turn. Check that the returned move is legal before committing it.
New Game, resign, or leaving the game invalidates the pending request.

Use worker termination and recreation for immediate user cancellation. A
cancel message alone cannot interrupt a synchronous search already running
inside that worker. A worker failure must leave the board unchanged, clear the
busy state, and offer retry or New Game. Do not silently invoke server search.

### Search budget

Keep the existing fixed-depth function for parity tests. Add iterative
deepening for gameplay, with deadline checks during traversal. Return the
last fully completed depth when the budget expires; never use a partially
searched iteration as an exact result. Ensure an interrupted traversal unwinds
its mutable board correctly. If no depth completes, return an explicitly
marked legal fallback without inventing a score or completed depth.

Start validation with a 250 ms normal-play search budget and a maximum depth
of 10. These are proposed implementation defaults, not benchmark-proven
deadlines. The existing depth selection can cap the horizon; it must not
bypass the time limit. Measure actual deadline overshoot and end-to-end move
latency, including worker messages, before accepting those defaults.

### Source and build layout

Use `browser/` for the production browser source and its scoped build tools.
Build a self-contained static output at `dist/browser/`, with relative asset
and worker URLs. Adapt the existing theme assets during the build rather than
maintaining a second hand-edited copy of all themes. Keep generated output
separate from source and exclude it from normal source commits.

Promote the CPU engine into one maintained source location. Point the
experiment harness at that engine's build for future comparisons, while
retaining historical measurements and their commits. Avoid two diverging
production and experimental CPU implementations.

The current [server client](../static/game-client.js) depends on tokens, game
slots, expiry, and API calls. Build a separate browser controller and output
first. Preserve the existing Lisp/Redis application during this integration.
Do not change the live deployment as part of implementation.

## Implementation sequence

1. Promote the engine and extract shared rules. Preserve the fixed-depth API
   and verify the retained fixture and seeded-corpus results against Lisp.
2. Implement bounded search and the worker contract. Test deadline handling,
   cancellation, worker failure, and stale results before connecting the UI.
3. Prepare distinct static mockups for the necessary UI changes, including
   removal of server slot/expiry messages, and obtain a layout choice before
   editing real components. Then wire the chosen UI to local game state.
4. Build the static output and exercise complete games, AI-first play,
   reset during search, keyboard input, all themes, wins, and draws.
5. Run the acceptance checks on the A52s and an ordinary laptop. Document
   browser coverage and any remaining unsupported behaviour.
6. Prepare a reviewable change and static-host instructions. Select the host
   and obtain deployment approval separately. Do not merge without approval.

## Acceptance criteria

- Fixed-depth moves and scores preserve the sequential Lisp reference within
  the existing serialized-score tolerance. Investigate mismatches; do not
  weaken the reference to accept changed behaviour.
- Shared rules reject full-column moves and moves after a finished game.
- A completed timed result matches fixed-depth search at its reported depth.
  Deadline expiry and fallback results are distinguishable from exact results.
- Resetting or resigning during search cannot apply an old result to a new
  game. Worker errors leave a recoverable UI rather than a permanent spinner.
- Real-browser tests exercise actual workers. Tests for deadlines use a
  controlled clock where appropriate; device measurements check real timing.
- Search does not block main-thread input or rendering. Record completed
  depths, move latency, budget overshoot, and responsiveness on target devices.
- A complete game works from the static output with all game API requests
  unavailable. The network trace contains no server-search, slot, or heartbeat
  calls. Verify relative assets when served under a URL subpath.
- The production output contains no WebGPU shaders, JSCL runtime, benchmark
  result files, benchmark upload server, or server credentials.
- New tests cover plausible defects and have targeted failure demonstrations.
  Finish the existing engine checks and the device acceptance run before release.

## Follow-up work

Laptop measurements remain useful for coverage but do not block this engine
choice. Consider transposition tables, bitboards, or other CPU optimizations
only if measured gameplay requirements are unmet. Treat stronger play, offline
installation, saved games, multiplayer, and competitive score validation as
separate work rather than requirements for this first static version.

The original server's parallel search differed from the sequential reference
in three benchmark cases; details are in the report. Preserve that finding.
This plan uses the sequential reference and does not include a server bug fix.
