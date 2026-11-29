# Static Connect 4

Run these commands from the repository root with Node.js 22.6 or newer.

```sh
npm --prefix browser ci
npm --prefix browser run build
```

Serve `dist/browser/` with any static HTTP host. Set the document root to
that directory, or mount it under a path such as `/games/connect4/`. Serve
`.js` files as JavaScript and `.woff2` files as `font/woff2`. The entry point
is `index.html`, which opens the Sunset theme. The build includes the other
seven themes and their Latin webfonts. Open the HTTP URL in a browser that
supports module workers.

On a phone, the board comes before the game controls. Game settings
opens the first-player and depth controls. AI Debug opens separately and
stays open across moves. On desktop, use the Debug checkbox.

Debug shows immediate wins and threats, scores by column, the chosen move,
the completed depth, and timings. A score marked `≤` is an upper bound
from a pruned search. When the deadline interrupts the first iteration,
the fallback has no search score.

The depth selector defaults to 10 and can be set as high as 11. Time limit is on by default and gives
each AI move up to 3 seconds to search. Turn it off before starting a game
to search to the selected depth, or to the end when fewer moves remain.
The AI takes an immediate win or blocks an immediate threat before searching.
Debug reports these moves without a completed search depth.
New Game and Resign remain available below the board on mobile. Press `N`
to start a new game from the keyboard.

## Source map

| File | Responsibility |
| --- | --- |
| [rules.ts](src/game/rules.ts) | Replay legal histories, drop and undo pieces, and detect wins and draws. |
| [engine.ts](src/game/engine.ts) | Evaluate and search a position at a fixed depth or within a time budget. |
| [search-protocol.ts](src/game/search-protocol.ts) and [worker.ts](src/game/worker.ts) | Validate messages and execute search in a dedicated worker. |
| [worker-client.ts](src/game/worker-client.ts) | Start and cancel searches and handle worker failures. |
| [controller.ts](src/game/controller.ts) | Own the move history, turn state, and request lifecycle. |
| [game-page.ts](src/ui/game-page.ts) and [board-view.ts](src/ui/board-view.ts) | Bind the existing controls and render game state. |
| [build-themes.ts](scripts/build-themes.ts) | Generate browser versions of the existing theme pages. |

The controller derives each position from the move history. Each search gets
a snapshot and runs on its own board in the worker. A timeout returns the last
fully searched depth, or a legal fallback with no score or depth when the
first iteration cannot finish. Reset or resignation terminates the worker
and invalidates the current request.

## Checks

Run `npm --prefix browser run check` after installing Chromium to run the same
browser and CPU checks as GitHub Actions.

```sh
npm --prefix browser test
npm --prefix browser exec -- playwright install chromium
npm --prefix browser run test:browser
npm --prefix experiments/browser-ai/cpu test
node experiments/browser-ai/check-parity.mjs
```

The Chromium suite serves the production build under a URL subpath. It
plays a win and draw from the keyboard, opens and plays all eight themes at
1366 px and 390 px widths, and covers computer-first play, reset, and retry
after a worker load failure. It also checks the phone layout and Debug. The CPU checks compare fixed-depth search with
the retained sequential Lisp fixture and seeded corpus.

## Timing and device coverage

With the earlier 250 ms budget, five moves in headless Chromium 153 on
an Intel Core i7-7700 Linux host completed depths 7–8. Worker search took 250.0–250.1 ms,
with at most 0.1 ms reported budget overshoot. Round-trip time was
250.3–265.7 ms, including worker startup on the first move. The page
scheduled 15–16 animation frames during each search, with a longest frame
gap of 16.8 ms in this sample.

The Samsung Galaxy A52s completed a full game in Brave over Tailscale.
The final move reached depth 7 with 91,456 evaluations, 250.0 ms search
time, and 250.9 ms round-trip time. The phone run informed the board-first layout. The browser tests verify
the layout at a 390 px viewport across all eight themes.

A separate A52s benchmark ran four fixed-depth samples on the empty board,
a midgame position, and a forced block. At depth 11, the median round trips
were 2.70 s, 1.53 s, and 5.45 s respectively. With the time limit enabled,
the game also spends time on shallower searches, so it can stop below 11.

An ordinary laptop, Firefox, and Safari remain to be checked. The
[benchmark report](../experiments/browser-ai/REPORT.md) contains the
earlier A52s fixed-depth measurements.
