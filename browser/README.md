# Static Connect 4

## Build and serve

Run these commands from the repository root with Node.js 22.6 or newer.

```sh
npm --prefix browser ci
npm --prefix browser run build
```

Serve `dist/browser/` with any static HTTP host. Use it as the document
root or mount it under a path such as `/games/connect4/`. Serve `.js` files
as JavaScript and `.woff2` files as `font/woff2`. Open the HTTP URL in a
browser that supports module workers. The entry point is `index.html`.
The build copies [assets/](assets/) and adds the compiled JavaScript. The
assets are the page, its stylesheet, the Latin Quicksand webfont, the
favicon, the link preview image, and a Cloudflare `_redirects` file that
sends the old theme URLs, such as `/neon`, to the game.

The link preview image, `assets/og-image.jpg`, is rendered from
[og/og-image.html](og/og-image.html). After you change that page, run
`npm --prefix browser run og-image` and commit the new JPEG. The page's
`og:image` URL points at the production domain, so pull request previews
show the production image.

## Cloudflare Pages deployments

The GitHub Actions workflow tests the browser game and uploads the checked
`dist/browser/` artifact to the `connect4-lisp-web` Pages project with
Wrangler. Pushes to `main` and manual runs from `main` deploy production.
Pull requests into `main` from branches in the same repository deploy to
`pr-<number>.connect4-lisp-web.pages.dev`. Fork pull requests run the
checks only. Just before each upload, the workflow checks that the commit
is still at the head of `main` or the open pull request. The deploy job
summary has the Pages URL.
[GitHub Actions workflow](../.github/workflows/browser-pages.yml) ·
[Production game](https://connect4.andrewjmcdonald.com/) ·
[Pages URL](https://connect4-lisp-web.pages.dev/)

### Renew deployment credentials

1. Create a replacement API token in Cloudflare with the account-level
   **Cloudflare Pages: Edit** permission. Scope the token to the account
   that owns the Pages project. [Cloudflare's Direct Upload guide](https://developers.cloudflare.com/pages/how-to/use-direct-upload-with-continuous-integration/)
2. In GitHub, open the repository's **Settings → Secrets and variables →
   Actions**. Update the `CLOUDFLARE_API_TOKEN` repository secret with the
   replacement token. Set `CLOUDFLARE_ACCOUNT_ID` to the Pages project's
   account ID if that secret is missing or the account has changed.
   [GitHub's guide to Actions secrets](https://docs.github.com/en/actions/how-tos/write-workflows/choose-what-workflows-do/use-secrets)
3. Verify a successful deploy from a current same-repository pull request
   and open the preview URL in the job summary. Then revoke the old token.

## Gameplay and search

On a wide landscape screen the board is on the left and the controls,
status, and Debug are in a sidebar on the right. On a phone the board
appears above the controls. Open Game settings to choose the first player
and search depth. AI Debug opens separately and stays open across moves.
On desktop, use the Debug checkbox. The controls include New Game and
Resign. Press N to start a new game from the keyboard. The Light and Dark
buttons at the top right switch the colour mode. The game follows the
system setting until you pick one, and then the browser remembers the
choice.

The depth selector defaults to 1 and goes up to 11. Time limit is on by
default and sets a 3-second search budget per AI move. With the limit on,
the worker searches successively deeper and returns the last fully
completed result if time runs out. If it cannot finish depth one, it
returns a legal fallback with no search score or completed depth. Turn the
limit off before starting a game to search at the selected depth, capped
by the number of empty cells.

With either time setting, the worker first checks for a winning move and
then for an opponent win it can block. It takes the first applicable move
in centre-first order and skips depth search. Debug shows the reason and
displays a dash for the completed depth. For searched moves, Debug shows column
scores, the chosen move, completed depth, and timings. A score marked `≤`
is an upper bound from a pruned search. Positive scores are green and
negative scores are red.

A strip under the board always shows the column scores from the AI's last
move and highlights the column it chose. On a phone, Debug shows its
values as small tiles to keep the panel short.

## Source map

| File | Responsibility |
| --- | --- |
| [rules.ts](src/game/rules.ts) | Replay legal histories, drop and undo pieces, and detect wins and draws. |
| [engine.ts](src/game/engine.ts) | Find immediate tactics and run fixed-depth or time-limited search. |
| [search-protocol.ts](src/game/search-protocol.ts) and [worker.ts](src/game/worker.ts) | Validate messages and execute search in a dedicated worker. |
| [worker-client.ts](src/game/worker-client.ts) | Start and cancel searches and handle worker failures. |
| [controller.ts](src/game/controller.ts) | Own the move history, turn state, and request lifecycle. |
| [index.html](assets/index.html) and [game.css](assets/game.css) | Lay out the game page in light and dark. |
| [game-page.ts](src/ui/game-page.ts) and [board-view.ts](src/ui/board-view.ts) | Bind controls and render game state. |
| [color-mode.ts](src/ui/color-mode.ts) | Switch and remember the colour mode. |
| [copy-assets.ts](scripts/copy-assets.ts) | Copy the page, stylesheet, font, and redirects into the build. |

The controller derives each position from the move history. Each search
gets a snapshot and runs on its own board in the worker. Reset or
resignation terminates the worker and invalidates the current request.

## Checks

After installing the browser package dependencies, run the same checks as
GitHub Actions.

```sh
npm --prefix browser exec -- playwright install chromium
npm --prefix browser run check
```

The Chromium suite serves the build under a URL subpath. It plays a win and
draw from the keyboard, plays at 1366 px and 390 px, and tests
computer-first play, reset, and retry after a worker load failure. It
checks the colour mode, the score strip and its colours, and that the
board and a filled Debug panel fit side by side on laptop screens.
It also checks the phone layout and the Debug output for an immediate block.
The CPU checks compare fixed-depth search with the saved sequential Lisp
fixture and seeded corpus.

## Historical timings and device coverage

With the earlier 250 ms budget, five moves in headless Chromium 153 on an
Intel Core i7-7700 Linux host completed depths 7–8. Worker search took
250.0–250.1 ms and round-trip time was 250.3–265.7 ms, including worker
startup on the first move. The page scheduled 15–16 animation frames during
each search, with a longest frame gap of 16.8 ms in this sample.

A Samsung Galaxy A52s completed a full game in Brave with that budget.
The final move reached depth 7 with 91,456 evaluations, 250.0 ms search
time, and 250.9 ms round-trip time. The phone run informed the board-first
layout.

A separate A52s benchmark ran four fixed-depth samples per position at
depth 11. Median round trips were 2.70 s for the empty board, 1.53 s for the
midgame position, and 5.45 s for the forced block. The benchmark ran the
full fixed-depth search on each board. During play the worker would take
that block before starting the search. When the worker does search with
the time limit on, all iterations count towards the same budget and the
worker can stop below the depth cap.

Ordinary laptop, Firefox, and Safari coverage remains unverified.
[Earlier engine benchmark results](../experiments/browser-ai/REPORT.md)
