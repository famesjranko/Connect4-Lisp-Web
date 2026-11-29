import assert from "node:assert/strict";
import { mock, test } from "node:test";
import { GameController, type GameView } from "../src/game/controller.js";
import type { TimedResult } from "../src/game/engine.js";
import type { Column } from "../src/game/rules.js";
import { SEARCH_BUDGET_MS, type SearchRequest } from "../src/game/search-protocol.js";
import type { SearchClient } from "../src/game/worker-client.js";

interface PendingSearch {
  readonly request: SearchRequest;
  resolve(result: TimedResult): void;
  reject(error: Error): void;
}

function createGame() {
  const searches: PendingSearch[] = [];
  // Pending promises remain settleable after cancellation to exercise late replies.
  const cancel = mock.fn();
  const client: SearchClient = {
    findMove(request) {
      return new Promise((resolve, reject) => searches.push({ request, resolve, reject }));
    },
    cancel,
  };
  const render = mock.fn<(view: GameView) => void>();
  const game = new GameController(client, render);
  return { game, searches, cancel, render };
}

function resultFor(column: Column): TimedResult {
  return {
    column,
    score: 3,
    completedDepth: 2,
    reason: "depth-limit",
    diagnostics: { columns: [], instantWins: [], threats: [] },
    evaluations: 13,
    elapsedMs: 1,
  };
}

test("the computer plays X when it opens the game", async () => {
  // Given an idle controller and a search client that can supply an opening move.
  const { game, searches, render } = createGame();
  const maxDepth = 4;
  const result = resultFor(3);

  // When a computer-first game starts.
  game.newGame(true, maxDepth);

  // Then the computer searches the empty board before the human can play.
  assert.equal(searches.length, 1);
  const [opening] = searches;
  assert.ok(opening);
  const { requestId, ...request } = opening.request;
  assert.ok(Number.isSafeInteger(requestId) && requestId > 0);
  assert.deepEqual(request, {
    revision: game.view.revision,
    moves: [],
    maxDepth,
    budgetMs: SEARCH_BUDGET_MS,
  });
  assert.equal(game.view.humanPiece, -1);
  assert.equal(game.view.status.kind, "computer");
  assert.deepEqual(game.view.legalColumns, []);

  // When the search returns the opening move.
  opening.resolve(result);
  await Promise.resolve();

  // Then X appears in the selected column and O can play.
  assert.equal(game.view.status.kind, "human");
  assert.deepEqual(game.view.legalColumns, [0, 1, 2, 3, 4, 5, 6]);
  assert.equal(game.view.cells[18], 1);
  assert.equal(game.view.cells.filter(cell => cell !== 0).length, 1);
  assert.ok(game.view.search);
  const { roundTripMs, ...stats } = game.view.search;
  assert.ok(Number.isFinite(roundTripMs) && roundTripMs >= 0);
  assert.deepEqual(stats, result);
  assert.deepEqual(render.mock.calls.at(-1)?.arguments[0], game.view);
});

test("reset ignores an old result while the new game is searching", async () => {
  // Given a human-first game waiting for a computer response.
  const { game, searches, cancel, render } = createGame();
  game.newGame(false, 4);
  game.play(0);
  const oldSearch = searches[0]!;
  const cancellations = cancel.mock.callCount();

  // When reset starts a new computer search and the old search returns a move.
  game.newGame(true, 5);
  assert.equal(searches.length, 2);
  const newSearch = searches[1]!;
  const resetView = game.view;
  const rendersAfterReset = render.mock.callCount();
  oldSearch.resolve(resultFor(6));
  await Promise.resolve();

  // Then reset cancels the old search and the late reply leaves the new game unchanged.
  assert.equal(cancel.mock.callCount(), cancellations + 1);
  assert.notEqual(newSearch.request.requestId, oldSearch.request.requestId);
  assert.notEqual(newSearch.request.revision, oldSearch.request.revision);
  assert.deepEqual(newSearch.request.moves, []);
  assert.deepEqual(oldSearch.request.moves, [0]);
  assert.deepEqual(game.view, resetView);
  assert.equal(render.mock.callCount(), rendersAfterReset);

  // When the new search returns its move.
  newSearch.resolve(resultFor(2));
  await Promise.resolve();

  // Then the move opens the new game and passes the turn to the human.
  assert.equal(game.view.status.kind, "human");
  assert.equal(game.view.cells[12], 1);
  assert.equal(game.view.cells.filter(cell => cell !== 0).length, 1);
});

test("resigning cancels the search and discards a late move", async () => {
  // Given a human-first game waiting for a computer response.
  const { game, searches, cancel, render } = createGame();
  game.newGame(false, 4);
  game.play(0);
  const waiting = game.view;
  const cancellations = cancel.mock.callCount();

  // When the human resigns and the cancelled search returns a move.
  game.resign();
  const rendersAfterResign = render.mock.callCount();
  searches[0]!.resolve(resultFor(3));
  await Promise.resolve();

  // Then the game remains resigned with the board and search stats from before resignation.
  assert.equal(cancel.mock.callCount(), cancellations + 1);
  assert.equal(game.view.status.kind, "resigned");
  assert.deepEqual(game.view.cells, waiting.cells);
  assert.deepEqual(game.view.search, waiting.search);
  assert.deepEqual(game.view.legalColumns, []);
  assert.equal(render.mock.callCount(), rendersAfterResign);
});

test("leaving a game discards an error from the cancelled search after retry", async () => {
  // Given a game waiting for a computer response.
  const { game, searches, cancel, render } = createGame();
  game.newGame(true, 4);
  const cancellations = cancel.mock.callCount();

  // When the player leaves during search.
  game.leave();

  // Then leaving cancels the search and exposes an interrupted state.
  assert.equal(cancel.mock.callCount(), cancellations + 1);
  assert.deepEqual(game.view.status, { kind: "error", message: "Computer search was interrupted." });

  // When the player retries and the cancelled search rejects.
  game.retry();
  const rendersAfterRetry = render.mock.callCount();
  const cancellationsAfterRetry = cancel.mock.callCount();
  searches[0]!.reject(new Error("Cancelled search rejected"));
  await Promise.resolve();

  // Then the late error leaves the retry in progress.
  assert.equal(searches.length, 2);
  assert.equal(game.view.status.kind, "computer");
  assert.equal(render.mock.callCount(), rendersAfterRetry);
  assert.equal(cancel.mock.callCount(), cancellationsAfterRetry);
});

test("a worker failure preserves the board and allows retrying the same turn", async () => {
  // Given a human move and a computer search in progress.
  const { game, searches, cancel, render } = createGame();
  game.newGame(false, 4);
  game.play(1);
  const waiting = game.view;
  const cancellations = cancel.mock.callCount();

  // When the worker fails.
  searches[0]!.reject(new Error("Worker failed"));
  await Promise.resolve();

  // Then the controller clears the search and renders a recoverable error on the same board.
  assert.equal(cancel.mock.callCount(), cancellations + 1);
  assert.deepEqual(game.view.status, { kind: "error", message: "Worker failed" });
  assert.deepEqual(game.view.cells, waiting.cells);
  assert.deepEqual(game.view.search, waiting.search);
  assert.deepEqual(render.mock.calls.at(-1)?.arguments[0], game.view);

  // When the player retries and the new search returns a legal move.
  game.retry();
  assert.equal(searches.length, 2);
  assert.deepEqual(searches[1]!.request.moves, [1]);
  searches[1]!.resolve(resultFor(3));
  await Promise.resolve();

  // Then the legal move passes the turn back to the human.
  assert.equal(game.view.status.kind, "human");
  assert.equal(game.view.cells[6], 1);
  assert.equal(game.view.cells[18], -1);
});

test("a result in a full column preserves the board and allows retry", async () => {
  // Given a full center column and a computer search after a move in an open column.
  const { game, searches } = createGame();
  game.newGame(false, 4);
  for (let turn = 0; turn < 3; turn++) {
    game.play(3);
    searches[turn]!.resolve(resultFor(3));
    await Promise.resolve();
  }
  assert.equal(game.view.status.kind, "human");
  assert.ok(!game.view.legalColumns.includes(3));
  game.play(1);
  const waiting = game.view;

  // When the worker chooses the full column.
  searches[3]!.resolve(resultFor(3));
  await Promise.resolve();

  // Then the controller reports the illegal move and preserves the board and prior stats.
  assert.deepEqual(game.view.status, { kind: "error", message: "Computer returned an illegal move" });
  assert.deepEqual(game.view.cells, waiting.cells);
  assert.deepEqual(game.view.search, waiting.search);

  // When the player retries and the worker chooses an open column.
  game.retry();
  assert.equal(searches.length, 5);
  assert.deepEqual(searches[4]!.request.moves, [3, 3, 3, 3, 3, 3, 1]);
  searches[4]!.resolve(resultFor(2));
  await Promise.resolve();

  // Then the computer piece appears in the open column and the human can play.
  assert.equal(game.view.status.kind, "human");
  assert.equal(game.view.cells[12], -1);
});

test("the time limit setting is included in each new game request", () => {
  // Given a controller with a computer-first game.
  const { game, searches } = createGame();

  // When the player starts with each time limit setting.
  game.newGame(true, 10);
  game.newGame(true, 10, false);

  // Then the enabled game uses three seconds and the disabled game has no deadline.
  assert.deepEqual(searches.map(search => search.request.budgetMs), [3_000, null]);
});
