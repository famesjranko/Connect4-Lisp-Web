# Connect 4

[Play Connect 4](https://connect4.andrewjmcdonald.com/) ·
[Open on Cloudflare Pages](https://connect4-lisp-web.pages.dev/)

Play against the computer in your browser. The game opens in the Sunset theme,
and the theme menu offers seven others. Click a column or press 1–7 to drop a
piece. Use the left and right arrow keys to select a column, then press Enter
or Space to drop. Press N to start a new game.

I wrote the original Connect 4 player in Common Lisp at university. This
repository contains a browser port of its heuristic and alpha-beta search
alongside the earlier Lisp web app.
[Original university project](https://github.com/famesjranko/Connect4-Heuristic-Player)

## Browser game

Cloudflare Pages serves the static build. The page keeps the move history in
memory and sends a snapshot to a dedicated Web Worker for each computer turn.
The worker runs the TypeScript search, so the page stays responsive while the
computer chooses a move. A full game runs without game API requests.

Build locally from the repository root with Node.js 22.6 or newer.

```sh
npm --prefix browser ci
npm --prefix browser run build
```

Serve `dist/browser/` over HTTP. Its `index.html` opens `sunset.html`.
The build adapts the theme pages from `static/` and adds the browser game
code and local fonts.
[Build, checks, and deployment](browser/README.md)

I chose TypeScript CPU search after testing it alongside compiled Lisp and
WebGPU prototypes. Fixed-depth checks compare its moves and scores with the
sequential Lisp reference.
[Design decision and original plan](docs/browser-cpu-plan.md) ·
[Benchmark report](experiments/browser-ai/REPORT.md)

## Lisp and Redis server

The earlier web app runs in SBCL with Hunchentoot. Its JavaScript client
sends a game token with each move. The server loads the board from Redis,
validates the move, and runs the Lisp AI. It uses a transposition table and
runs parallel root search at depth 4 and above.

The server allocates game slots atomically in Redis and refreshes each
game's expiry when it receives a heartbeat. It limits active games,
clamps requested search depth, and applies per-IP rate limits to game
creation and moves. App instances can share Redis. Concurrent moves for
the same token can still overlap between loading and saving the board.

Start the app and Redis from the repository root.

```sh
docker compose up --build
```

Open the app on port 8080. The Compose configuration sets the default search
depth to 4 and caps it at 8. To change the port, AI settings, Redis
connection, or game limits, see the settings in the
[Compose file](docker-compose.yml), [server](web-server.lisp), and
[Redis adapter](src/redis.lisp).
[Server configuration and API reference](docs/lisp-web-server.md)

| Route | Purpose |
| --- | --- |
| `/api/new-game` | Create a game and return its token. |
| `/api/move` | Submit a column and return the updated board. |
| `/api/game` | End a game. |
| `/api/heartbeat` | Refresh a game's expiry time. |
| `/api/debug` | Evaluate the current board. |
| `/api/health` | Report Redis status and slot counts. |

Run `bash test-game-slots.sh` against a disposable Compose stack on port
8080. The script clears existing games from that stack's Redis at startup.

## Project structure

| Path | Contents |
| --- | --- |
| [browser/](browser/) | TypeScript game controller, worker, UI, static build tools, and tests. |
| [static/](static/) | Eight theme pages and the Lisp server's JavaScript client. |
| [web-server.lisp](web-server.lisp) and [src/](src/) | Hunchentoot API, Lisp game engine, and Redis game store. |
| [experiments/browser-ai/](experiments/browser-ai/) | Engine prototypes, benchmark harnesses, and reference data. |

The minimax algorithm is based on code from *Artificial Intelligence* by
Elaine Rich and Kevin Knight (McGraw Hill, 1991).
