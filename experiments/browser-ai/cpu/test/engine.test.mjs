import assert from "node:assert/strict";
import test from "node:test";
import { evaluate, search } from "../dist/engine.js";
import { depths, fixtures } from "../fixtures.mjs";

// Columns and scores come from SBCL 2.5.2 running the sequential Lisp engine.
// Counts are for this prototype's alpha-beta search without a transposition table.
const expected = {
  empty: [[3, 0, 13], [3, 1, 120], [3, 1, 1221]],
  opening: [[2, 4.7300004959106445, 20], [3, 6.7300004959106445, 132], [3, 18.920001983642578, 1085]],
  midgame: [[3, 4.190000534057617, 13], [3, 7.190000534057617, 166], [3, 10.190000534057617, 2071]],
  win: [[3, 50_000, 7], [3, 50_000, 43], [3, 50_000, 295]],
  block: [[3, 5.7300004959106445, 13], [3, 9.460000991821289, 85], [3, 9.920001983642578, 964]],
};

for (const [fixture, moves] of Object.entries(fixtures)) {
  for (const [index, depth] of depths.entries()) {
    test(`${fixture} matches the sequential Lisp score and column at depth ${depth}`, () => {
      // Given a shared fixture and its reference result.
      const [column, score, evaluations] = expected[fixture][index];

      // When the CPU engine searches the fixture.
      const result = search(moves, depth);

      // Then it returns the reference move and score and its own leaf count.
      assert.deepEqual(result, { column, score, evaluations });
    });
  }
}

test("heuristic rounds each single-float operation and depends on the player", () => {
  // Given a position with unequal threats from each side.
  const moves = fixtures.midgame;

  // When the position is evaluated for each player.
  const x = evaluate(moves, "x");
  const o = evaluate(moves, "o");

  // Then both scores match the Lisp single-float results exactly.
  assert.equal(x, -3.2699995040893555);
  assert.equal(o, 14.190000534057617);
});

test("the strategy switches after four more pieces on the preferred parity", () => {
  // Given three positions with a parity advantage of three, four, or four on both sides.
  const moves = [1, 0, 3, 2, 5, 4, 0, 6];

  // When each position is evaluated for X.
  const scores = [6, 7, 8].map(length => evaluate(moves.slice(0, length), "x"));

  // Then the default values give way to the matching strategy at the threshold.
  assert.deepEqual(scores, [2, -1, 0]);
});

test("depth zero evaluates for the side to move", () => {
  // Given an odd-length history with O to move.
  const moves = [3, 2, 3];

  // When the search runs at depth zero.
  const result = search(moves, 0);

  // Then it returns only O's static score.
  assert.deepEqual(result, { column: null, score: -7, evaluations: 1 });
});

test("equally good moves keep the first column in center-first order", () => {
  // Given an open-ended horizontal threat that X can finish in column 0 or 4.
  const moves = [1, 6, 2, 6, 3, 5];

  // When the search considers both moves.
  const result = search(moves, 2);

  // Then column 4 wins the tie because it comes first in move order.
  assert.equal(result.column, 4);
  assert.equal(result.score, 50_000);
});

const finishedWins = {
  "X horizontal": { moves: [...fixtures.win, 3], winner: "x" },
  "X rising diagonal": { moves: [0, 1, 1, 2, 6, 2, 2, 3, 6, 3, 5, 3, 3], winner: "x" },
  "X falling diagonal": { moves: [6, 5, 5, 4, 0, 4, 4, 3, 0, 3, 1, 3, 3], winner: "x" },
  "O vertical": { moves: [6, 0, 6, 0, 1, 0, 1, 0], winner: "o" },
};

for (const [description, { moves, winner }] of Object.entries(finishedWins)) {
  test(`${description} win ends the search`, () => {
    // Given a history that ends with a completed line.
    const loser = winner === "x" ? "o" : "x";

    // When the finished game is searched and scored.
    const result = search(moves, 4);
    const winnerScore = evaluate(moves, winner);
    const loserScore = evaluate(moves, loser);

    // Then the search returns no move and scores the loss for the next player.
    assert.deepEqual(result, { column: null, score: -50_000, evaluations: 1 });
    assert.equal(winnerScore, 50_000);
    assert.equal(loserScore, -50_000);
  });
}

const draw = [
  0, 6, 4, 5, 1, 1, 6, 0, 0, 3, 3, 1, 3, 0, 6, 5, 2, 1, 0, 6, 1,
  4, 6, 6, 2, 2, 2, 1, 2, 4, 2, 4, 5, 5, 5, 5, 3, 3, 3, 0, 4, 4,
];

test("a draw has no legal move and scores zero", () => {
  // Given a full board with no winner.
  const moves = draw;

  // When the finished game is searched and scored.
  const result = search(moves, 6);
  const score = evaluate(moves, "o");

  // Then both entry points return zero and the search returns no move.
  assert.deepEqual(result, { column: null, score: 0, evaluations: 1 });
  assert.equal(score, 0);
});

test("search skips full columns with an unfinished board", () => {
  // Given a board with only one legal move left.
  const moves = draw.slice(0, -1);

  // When the search reaches the final row.
  const result = search(moves, 6);

  // Then it picks the only open column and evaluates the resulting draw.
  assert.deepEqual(result, { column: 4, score: 0, evaluations: 1 });
});

const illegalHistories = [
  [null, /must be an array/],
  [[-1], /integer column/],
  [[7], /integer column/],
  [[2.5], /integer column/],
  [["3"], /integer column/],
  [Array(1), /integer column/],
  [Array(7).fill(0), /full column 0/],
  [[...finishedWins["X horizontal"].moves, 4], /finished game/],
  [[...draw, 0], /finished game/],
];

test("both entry points reject illegal histories", () => {
  // Given malformed histories and histories with illegal extra moves.
  const histories = illegalHistories;

  // When a caller passes each history to both entry points.
  for (const [moves, message] of histories) {
    const runSearch = () => search(moves, 2);
    const runEvaluate = () => evaluate(moves, "x");

    // Then both calls throw errors that describe the invalid history.
    assert.throws(runSearch, message);
    assert.throws(runEvaluate, message);
  }
});

test("search rejects invalid depths", () => {
  // Given a finished game and depth values outside the supported integer range.
  const { moves } = finishedWins["X horizontal"];
  const invalidDepths = [-1, 1.5, "2", NaN, Infinity, Number.MAX_SAFE_INTEGER + 1];

  // When a caller searches at each invalid depth.
  const calls = invalidDepths.map(depth => () => search(moves, depth));

  // Then every call throws a range error.
  for (const call of calls) assert.throws(call, RangeError);
});

test("evaluation rejects an unknown player", () => {
  // Given a player outside the X and O set.
  const player = "z";

  // When the caller evaluates a board for that player.
  const run = () => evaluate([], player);

  // Then the call throws a type error.
  assert.throws(run, TypeError);
});
