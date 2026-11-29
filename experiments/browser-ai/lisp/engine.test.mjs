import assert from "node:assert/strict";
import test from "node:test";
import { evaluate, search } from "./dist/engine.mjs";
import { depths, fixtures } from "./fixtures.mjs";

for (const fixture of fixtures) {
  test(`evaluates the ${fixture.name} position for either player`, () => {
    // Given an SBCL reference position and its scores from both perspectives.
    const { moves, scores: expected } = fixture;

    // When the browser engine evaluates the position for each player.
    const scores = [evaluate(moves, "x"), evaluate(moves, "o")];

    // Then the scores match the original single-float values.
    assert.deepEqual(scores, expected);
  });

  for (const [index, depth] of depths.entries()) {
    test(`searches the ${fixture.name} position to depth ${depth}`, () => {
      // Given an SBCL reference search and its expected evaluation count.
      const [column, score, evaluations] = fixture.searches[index];

      // When the browser engine searches that position.
      const result = search(fixture.moves, depth);

      // Then it matches the reference move, value, and evaluation count.
      assert.deepEqual(result, { column, score, evaluations });
    });
  }
}

test("clears the transposition table between searches", () => {
  // Given an odd-length history and the native O-to-move result at depth two.
  const moves = [3];
  const expected = { column: 2, score: -7, evaluations: 19 };

  // When the engine searches it before and after a deeper search.
  const first = search(moves, 2);
  search([], 4);
  const repeated = search(moves, 2);

  // Then neither call inherits search entries from a previous call.
  assert.deepEqual(first, expected);
  assert.deepEqual(repeated, expected);
});

test("returns no move for a completed game", () => {
  // Given a history ending in an X win.
  const moves = [0, 6, 1, 6, 2, 5, 3];

  // When the engine searches as O.
  const result = search(moves, 2);

  // Then O has no move and receives the terminal loss score.
  assert.deepEqual(result, { column: null, score: -50000, evaluations: 1 });
});

test("scores a completed draw as zero", () => {
  // Given a full board on which neither player has won.
  const moves = [
    1, 3, 1, 5, 5, 0, 1, 3, 4, 4, 5, 0, 4, 5, 3, 3, 0, 2, 6, 2, 6,
    4, 4, 2, 2, 1, 1, 1, 0, 3, 3, 4, 0, 5, 5, 2, 2, 6, 6, 6, 6, 0,
  ];

  // When the engine searches that board.
  const result = search(moves, 2);

  // Then no move remains and the evaluation is a draw.
  assert.deepEqual(result, { column: null, score: 0, evaluations: 1 });
});

for (const [name, moves, error] of [
  ["out-of-range move", [7], /integers from 0 to 6/],
  ["move in a full column", [0, 0, 0, 0, 0, 0, 0], /full column/],
  ["move after a win", [0, 6, 1, 6, 2, 5, 3, 4], /after a win/],
]) {
  test(`rejects a history with a ${name}`, () => {
    // Given an invalid move history.
    const history = Object.freeze(moves);

    // When the engine tries to replay it through either public entry point.
    const runSearch = () => search(history, 2);
    const runEvaluation = () => evaluate(history, "x");

    // Then both calls reject it with the cause.
    assert.throws(runSearch, error);
    assert.throws(runEvaluation, error);
  });
}
