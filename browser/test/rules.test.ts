import assert from "node:assert/strict";
import { test } from "node:test";
import { legalColumns, replay } from "../src/game/rules.js";

test("replay rejects a seventh move into a column", () => {
  // Given a playable position with a full center column.
  const moves = [3, 3, 3, 3, 3, 3];
  assert.deepEqual(legalColumns(replay(moves)), [0, 1, 2, 4, 5, 6]);

  // When replay receives another center move.
  const history = [...moves, 3];

  // Then replay rejects the full-column move.
  assert.throws(() => replay(history), { name: "RangeError", message: /full column 3/ });
});

test("replay rejects a move after a win even when the column has space", () => {
  // Given a horizontal win for X with the last column empty.
  const moves = [0, 0, 1, 1, 2, 2, 3];
  assert.deepEqual(replay(moves).outcome, { kind: "win", winner: "x", line: [0, 6, 12, 18] });

  // When replay receives another move into the empty column.
  const history = [...moves, 6];

  // Then replay rejects the move after the game ended.
  assert.throws(() => replay(history), { name: "RangeError", message: /finished game/ });
});
