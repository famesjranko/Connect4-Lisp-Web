import assert from "node:assert/strict";
import test from "node:test";
import { depths, fixtures } from "./benchmark.mjs";
import { search } from "./cpu.mjs";

// Exhaustive negamax over src/connect-4.lisp and src/heuristic.lisp.
// Each tuple is the column, single-float score, and static evaluation count.
const oracle = {
  empty: [[3, 0, 49], [3, 1, 2401], [3, 1, 117649]],
  opening: [[2, 4.730000495910645, 49], [3, 6.730000495910645, 2365], [3, 18.920001983642578, 112540]],
  midgame: [[3, 4.190000534057617, 49], [3, 7.190000534057617, 2395], [3, 10.190000534057617, 113566]],
  win: [[3, 50000, 43], [3, 50000, 1843], [3, 50000, 76193]],
  block: [[3, 5.730000495910645, 49], [3, 9.460000991821289, 2011], [3, 9.920001983642578, 80835]],
};

for (const { name, moves } of fixtures) {
  for (const [index, depth] of depths.entries()) {
    test(`${name} at depth ${depth} agrees with the Lisp oracle`, () => {
      // Given a position with an exhaustive Lisp search result.
      const [column, score, evaluations] = oracle[name][index];

      // When the CPU reference searches from the same position.
      const result = search(moves, depth);

      // Then the move, score, and evaluation count match the oracle.
      assert.deepEqual(result, { column, score: Math.fround(score), evaluations });
    });
  }
}

test("O plays next after an odd number of moves", () => {
  // Given an odd-length history in which X threatens to win on column 3.
  const moves = [0, 6, 1, 6, 2, 5, 4];

  // When the CPU reference searches two plies.
  const result = search(moves, 2);

  // Then O blocks the threat and gets the score from the Lisp oracle.
  assert.deepEqual(result, { column: 3, score: -1, evaluations: 49 });
});

test("a completed diagonal win is scored from the losing side", () => {
  // Given a legal game that ended with a descending diagonal for X.
  const moves = [5, 5, 6, 6, 1, 6, 5, 1, 1, 0, 1, 5, 2, 2, 2, 1,
    2, 5, 0, 2, 1, 0, 2, 3, 0, 6, 4, 5, 6, 4, 3];

  // When the CPU reference searches the completed position.
  const result = search(moves, 6);

  // Then the game has no move and the side to play receives a loss.
  assert.deepEqual(result, { column: null, score: -50000, evaluations: 1 });
});

const drawHistory = [6, 1, 1, 5, 3, 2, 0, 6, 6, 1, 5, 5, 5, 4,
  6, 5, 2, 6, 1, 0, 0, 0, 2, 0, 5, 6, 1, 1, 0, 4, 4, 2, 4, 4,
  2, 4, 2, 3, 3, 3, 3, 3];

test("the last legal move can end the search in a draw", () => {
  // Given a position with one empty cell in column 3.
  const moves = drawHistory.slice(0, -1);

  // When the CPU reference searches six plies.
  const result = search(moves, 6);

  // Then it finds one move and evaluates the draw immediately.
  assert.deepEqual(result, { column: 3, score: 0, evaluations: 1 });
});

test("a completed draw has no move", () => {
  // Given a full board without a winner.
  const moves = drawHistory;

  // When the CPU reference searches the completed position.
  const result = search(moves, 6);

  // Then it reports no move and a zero score.
  assert.deepEqual(result, { column: null, score: 0, evaluations: 1 });
});

for (const { name, moves, depth, message } of [
  { name: "a depth beyond the work cap", moves: [], depth: 7, message: /Depth/ },
  { name: "a fractional column", moves: [0.5], depth: 2, message: /Move columns/ },
  { name: "an out-of-range column", moves: [7], depth: 2, message: /Move columns/ },
  { name: "a move in a full column", moves: [0, 0, 0, 0, 0, 0, 0], depth: 2, message: /full/ },
  { name: "a move after a win", moves: [0, 6, 1, 6, 2, 5, 3, 4], depth: 2, message: /after a win/ },
]) {
  test(`search rejects ${name}`, () => {
    // Given an invalid depth or move history.
    const expected = { name: "RangeError", message };

    // When the CPU reference validates the input.
    const searchInvalid = () => search(moves, depth);

    // Then it reports the corresponding range error.
    assert.throws(searchInvalid, expected);
  });
}
