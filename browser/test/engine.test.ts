import assert from "node:assert/strict";
import { test } from "node:test";
import { search, searchWithinBudget } from "../src/game/engine.js";

test("an immediate win takes priority over a deeper winning line", () => {
  // Given the A52s game position with a winning drop in column one.
  const moves = [7, 4, 7, 4, 4, 2, 6, 3, 5].map(column => column - 1);

  // When the AI considers its move without a time limit or with an exhausted budget.
  const results = [null, 0].map(budget => searchWithinBudget(moves, 11, budget, () => 0));

  // Then it plays the immediate win without searching and scores only the proven win.
  for (const result of results) {
    assert.equal(result.column, 0);
    assert.equal(result.completedDepth, null);
    assert.equal(result.evaluations, 0);
    assert.deepEqual(result.diagnostics.instantWins, [0]);
    assert.deepEqual(result.diagnostics.columns.filter(row => "score" in row), [
      { column: 0, kind: "exact", score: 50_000 },
    ]);
    assert.equal(result.reason, "immediate-win");
  }
});

test("an immediate block takes priority over search", () => {
  // Given a game where the human threatens a vertical win in column two.
  const moves = [2, 7, 1, 5, 2, 3, 2].map(column => column - 1);

  // When the AI chooses a move at depth one or with no time left.
  const results = [null, 0].map(budget => searchWithinBudget(moves, 1, budget, () => 0));

  // Then it blocks column two without claiming a depth or a score.
  for (const result of results) {
    assert.equal(result.column, 1);
    assert.equal(result.completedDepth, null);
    assert.equal(result.score, null);
    assert.equal(result.evaluations, 0);
    assert.deepEqual(result.diagnostics.threats, [1]);
    assert.equal(result.reason, "immediate-block");
  }
});

test("timed search matches fixed-depth search at the completed depth", () => {
  // Given a playable position and a clock that stays within the budget.
  const moves = [1, 2, 1, 2, 5];
  const maxDepth = 3;

  // When iterative deepening reaches the depth cap.
  const result = searchWithinBudget(moves, maxDepth, 10, () => 0);

  // Then the reported depth, move, and score agree with fixed-depth search.
  assert.equal(result.reason, "depth-limit");
  assert.equal(result.completedDepth, maxDepth);
  const expected = search(moves, result.completedDepth);
  assert.equal(result.column, expected.column);
  assert.equal(result.score, expected.score);
});

test("a deadline during an iteration keeps the previous completed result", () => {
  // Given a position where depths one and two choose different moves.
  const moves = [1, 2, 1, 2, 5];
  const first = search(moves, 1);
  const second = search(moves, 2);
  assert.notEqual(first.column, second.column);
  const budgetMs = 10;
  let reads = 0;
  // The first three reads mark the start, the preflight check, and depth one's completion.
  const now = () => ++reads <= 3 ? 0 : budgetMs;

  // When the clock reaches the deadline during depth two.
  const result = searchWithinBudget(moves, 4, budgetMs, now);

  // Then the evaluation count includes only part of depth two and the result comes from depth one.
  assert.equal(result.reason, "deadline");
  assert.equal(result.completedDepth, 1);
  assert.equal(result.column, first.column);
  assert.equal(result.score, first.score);
  assert.equal(result.elapsedMs, budgetMs);
  assert.ok(result.evaluations > first.evaluations);
  assert.ok(result.evaluations < first.evaluations + second.evaluations);
});

test("expiry at the first iteration falls back to an open column when the center is full", () => {
  // Given a full center column and a clock that expires at the first iteration's final check.
  const moves = [3, 3, 3, 3, 3, 3, 1];
  const budgetMs = 10;
  let reads = 0;
  const now = () => ++reads <= 2 ? 0 : budgetMs;

  // When depth one runs and reaches the deadline before its result is accepted.
  const { evaluations, diagnostics, ...result } = searchWithinBudget(moves, 4, budgetMs, now);

  // Then it reports the first open move in center-first order without a search score or depth.
  assert.ok(evaluations > 0);
  assert.deepEqual(diagnostics.columns.find(row => row.column === 3), { column: 3, kind: "full" });
  assert.ok(diagnostics.columns.every(row => row.kind === "unsearched" || row.kind === "full"));
  assert.deepEqual(result, {
    reason: "fallback",
    column: 2,
    score: null,
    completedDepth: null,
    elapsedMs: budgetMs,
  });
});


test("debug scores describe the completed search", () => {
  // Given a position where neither player can win in one move.
  const moves = [3, 2, 3, 5, 2];
  const maxDepth = 3;

  // When the computer searches to the cap.
  const result = searchWithinBudget(moves, maxDepth, 10, () => 0);

  // Then each score agrees with a full-window search or is an upper bound.
  assert.deepEqual(result.diagnostics.threats, []);
  assert.deepEqual(result.diagnostics.instantWins, []);
  assert.equal(result.diagnostics.columns.length, 7);
  assert.ok(result.diagnostics.columns.some(row => row.kind === "upper-bound"));
  for (const row of result.diagnostics.columns) {
    assert.ok("score" in row);
    const exact = -search([...moves, row.column], maxDepth - 1).score;
    if (row.kind === "exact") assert.equal(row.score + 0, exact + 0);
    else assert.ok(row.score >= exact);
  }
});

test("without a time limit the search completes the chosen depth", () => {
  // Given a position and a clock that advances far beyond the timed budget.
  const moves = [1, 2, 1, 2, 5];
  const depth = 4;
  let reads = 0;

  // When the worker searches without a budget.
  const result = searchWithinBudget(moves, depth, null, () => reads++ === 0 ? 0 : 60_000);

  // Then the result matches a complete search at the chosen depth.
  assert.equal(result.reason, "depth-limit");
  assert.equal(result.completedDepth, depth);
  const expected = search(moves, depth);
  assert.equal(result.column, expected.column);
  assert.equal(result.score, expected.score);
  assert.equal(result.evaluations, expected.evaluations);
});
