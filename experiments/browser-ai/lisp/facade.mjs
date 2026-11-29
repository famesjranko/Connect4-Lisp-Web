const { internals } = jscl;
const findSymbol = name => internals.intern(name, "COMMON-LISP-USER");
const runSearch = internals.lisp_to_js(findSymbol("BROWSER-SEARCH").fvalue);
const runEvaluate = internals.lisp_to_js(findSymbol("BROWSER-EVALUATE").fvalue);
const players = { x: findSymbol("X"), o: findSymbol("O") };
const nil = internals.intern("NIL");
const columnFull = internals.intern("COLUMN-FULL", "KEYWORD");
const gameOver = internals.intern("GAME-OVER", "KEYWORD");

function validateMoves(moves) {
  if (!Array.isArray(moves)) {
    throw new TypeError("Move history must be an array");
  }
  for (const move of moves) {
    if (!Number.isInteger(move) || move < 0 || move > 6) {
      throw new RangeError("Move columns must be integers from 0 to 6");
    }
  }
}

function checkHistory(result) {
  if (result === columnFull) {
    throw new RangeError("Move history plays in a full column");
  }
  if (result === gameOver) {
    throw new RangeError("Move history continues after a win");
  }
  return result;
}

export function search(moves, depth) {
  validateMoves(moves);
  if (!Number.isSafeInteger(depth) || depth < 0) {
    throw new RangeError("Search depth must be a non-negative safe integer");
  }
  const [column, score, evaluations] = checkHistory(runSearch(moves, depth));
  return { column: column === nil ? null : column, score, evaluations };
}

export function evaluate(moves, player) {
  validateMoves(moves);
  if (player !== "x" && player !== "o") {
    throw new RangeError('Player must be "x" or "o"');
  }
  return checkHistory(runEvaluate(moves, players[player]));
}
