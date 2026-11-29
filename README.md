<div align="center">

# Connect 4

Play against the computer in your browser.

[![TypeScript](https://img.shields.io/badge/TypeScript-5.9-3178C6?style=flat-square&logo=typescript&logoColor=white)](https://www.typescriptlang.org)
[![Node](https://img.shields.io/badge/Node-22.6%2B-339933?style=flat-square&logo=node.js&logoColor=white)](https://nodejs.org)
[![Common Lisp](https://img.shields.io/badge/Common_Lisp-SBCL-555555?style=flat-square)](docs/lisp-web-server.md)
[![CI](https://img.shields.io/github/actions/workflow/status/famesjranko/Connect4-Lisp-Web/browser-pages.yml?style=flat-square&label=CI)](https://github.com/famesjranko/Connect4-Lisp-Web/actions/workflows/browser-pages.yml)
[![Cloudflare Pages](https://img.shields.io/github/check-runs/famesjranko/Connect4-Lisp-Web/main?nameFilter=Deploy%20to%20Cloudflare%20Pages&style=flat-square&label=Cloudflare%20Pages&logo=cloudflare&logoColor=white)](https://github.com/famesjranko/Connect4-Lisp-Web/commits/main)

</div>

---

[Play Connect 4](https://connect4.andrewjmcdonald.com/)

The game includes eight themes and a debug panel that shows how the computer
evaluates moves. The TypeScript engine runs alpha-beta search in a Web Worker.
The browser game requires no game server.

## Controls

- Click a column or press **1–7** to drop a piece.
- Use the left and right arrow keys to select a column, then press **Enter**
  or **Space** to drop.
- Press **N** to start a new game.

## Build the browser game

Run from the repository root with Node.js 22.6 or newer.

```sh
npm --prefix browser ci
npm --prefix browser run build
```

Serve `dist/browser/` over HTTP and open `index.html`. The game starts in the
Sunset theme. See [browser build, tests, and deployment](browser/README.md)
for details.

## Run the Lisp server

The Common Lisp web app runs on SBCL with Hunchentoot and stores games in Redis.
Start both services from the repository root with Docker Compose.

```sh
docker compose up --build
```

Open the app on port 8080. See the [server configuration and API reference](docs/lisp-web-server.md)
for deployment settings. Concurrent moves for the same game can overlap
between loading and saving the board.

Run `bash test-game-slots.sh` only against a disposable Compose stack on port
8080. The script clears existing games from that stack's Redis at startup.

## Search engine

- [Original Common Lisp player](https://github.com/famesjranko/Connect4-Heuristic-Player)
- [Browser engine design](docs/browser-cpu-plan.md)
- [TypeScript, compiled Lisp, and WebGPU benchmarks](experiments/browser-ai/REPORT.md)

The minimax algorithm is based on code from *Artificial Intelligence* by
Elaine Rich and Kevin Knight (McGraw Hill, 1991).
