const COLUMNS = 7;
const ROWS = 6;
const MOVE_ORDER = [3, 2, 4, 1, 5, 0, 6];

export const MAX_DEPTH = 6;
export const MAX_LEAVES = COLUMNS ** MAX_DEPTH;
export const LEAF_WORDS = 8;
export const RESULT_WORDS = 4;

const DIRECTIONS = [[0, 1], [1, 0], [1, 1], [1, -1]];
const STEPS = [-1, 1];
const LOSS = -9;
const DRAW = -10;
const MATE_SCORE = 50000;
const DEFENSIVE_WEIGHT = Math.fround(1.91000008);

// The shader shares this line table and the default positional weights.
const lines = [];
for (const [dc, dr] of DIRECTIONS) {
  for (let col = 0; col < COLUMNS; col++) {
    for (let row = 0; row < ROWS; row++) {
      const endCol = col + 3 * dc;
      const endRow = row + 3 * dr;
      if (endCol >= COLUMNS || endRow < 0 || endRow >= ROWS) continue;
      for (let i = 0; i < 4; i++) {
        lines.push((col + i * dc) * ROWS + row + i * dr);
      }
    }
  }
}

export const tables = Uint32Array.from([...lines,
  1, 1, 1, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  3, 3, 3, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  1, 1, 1, 1, 1, 1,
]);

// Each column uses six two-bit cells from the bottom up, then three height bits.
function pieceAt(column, row) {
  return (column >>> (2 * row)) & 3;
}

function play(column, row, player) {
  return (column + (1 << 12)) | (player << (2 * row));
}

function wonAt(board, col, row, player) {
  for (const [dc, dr] of DIRECTIONS) {
    let count = 1;
    for (const step of STEPS) {
      let c = col + step * dc;
      let r = row + step * dr;
      while (c >= 0 && c < COLUMNS && r >= 0 && r < ROWS &&
             pieceAt(board[c], r) === player) {
        count++;
        c += step * dc;
        r += step * dr;
      }
    }
    if (count >= 4) return true;
  }
  return false;
}

function replay(moves) {
  if (!Array.isArray(moves) || moves.length > COLUMNS * ROWS) {
    throw new RangeError("Expected an array of up to 42 moves");
  }
  const board = new Uint32Array(COLUMNS);
  let player = 1;
  let won = false;
  for (const col of moves) {
    if (!Number.isInteger(col) || col < 0 || col >= COLUMNS) {
      throw new RangeError("Move columns must be integers from 0 to 6");
    }
    if (won) throw new RangeError("Move history continues after a win");
    const row = board[col] >>> 12;
    if (row === ROWS) throw new RangeError(`Column ${col} is full`);
    board[col] = play(board[col], row, player);
    won = wonAt(board, col, row, player);
    player = 3 - player;
  }
  return { board, player, won };
}

export function buildTree(moves, depth) {
  if (!Number.isInteger(depth) || depth < 1 || depth > MAX_DEPTH) {
    throw new RangeError(`Depth must be an integer from 1 to ${MAX_DEPTH}`);
  }
  const { board, player, won } = replay(moves);
  if (won || moves.length === COLUMNS * ROWS) {
    return { terminal: { column: null, score: won ? -MATE_SCORE : 0, evaluations: 1 } };
  }

  const leafLimit = COLUMNS ** depth;
  const nodes = new Int32Array((leafLimit * COLUMNS - 1) / (COLUMNS - 1));
  const leaves = new Uint32Array(leafLimit * LEAF_WORDS);
  const columns = MOVE_ORDER.filter(col => (board[col] >>> 12) < ROWS);
  let nodeCount = 0;
  let leafCount = 0;
  let evaluations = 0;

  // Preorder stream: nonnegative indices refer to heuristic inputs. The other
  // tokens represent terminal scores or the negative number of children.
  function visit(side, ply, winningMove) {
    if (winningMove || ply === COLUMNS * ROWS) {
      nodes[nodeCount++] = winningMove ? LOSS : DRAW;
      evaluations++;
      return;
    }
    if (ply === moves.length + depth) {
      const offset = leafCount * LEAF_WORDS;
      leaves.set(board, offset);
      leaves[offset + COLUMNS] = side;
      nodes[nodeCount++] = leafCount++;
      evaluations++;
      return;
    }

    const index = nodeCount++;
    let children = 0;
    for (const col of MOVE_ORDER) {
      const before = board[col];
      const row = before >>> 12;
      if (row === ROWS) continue;
      board[col] = play(before, row, side);
      visit(3 - side, ply + 1, ply >= 6 && wonAt(board, col, row, side));
      board[col] = before;
      children++;
    }
    nodes[index] = -children;
  }

  visit(player, moves.length, false);
  return { columns, nodes, leaves, leafCount, evaluations };
}

export function reduceTree(tree, readScore) {
  const { columns, nodes, evaluations } = tree;
  let cursor = 1;

  function readNode() {
    const token = nodes[cursor++];
    if (token >= 0) return readScore(token);
    if (token === LOSS) return -MATE_SCORE;
    if (token === DRAW) return 0;
    let best = -Infinity;
    for (let child = 0; child < -token; child++) {
      best = Math.max(best, -readNode());
    }
    return best;
  }

  let column = null;
  let score = -Infinity;
  for (const move of columns) {
    const value = -readNode();
    if (value > score) {
      column = move;
      score = value;
    }
  }
  return { column, score: score === 0 ? 0 : score, evaluations };
}

function lineScore(pieces, imminent) {
  if (pieces === 3) return imminent ? 97 : 9;
  return pieces === 2 && imminent ? 3 : 0;
}

function strategy(odd, even, standard) {
  if (odd - even > 3) return odd;
  if (even - odd > 3) return even;
  return standard;
}

export function scoreTotals(player, xLines, oLines, xStrategy, oStrategy) {
  const ownLines = player === 1 ? xLines : oLines;
  const ownStrategy = player === 1 ? xStrategy : oStrategy;
  const opponent = player === 1 ? oLines + oStrategy : xLines + xStrategy;
  const weighted = Math.fround(DEFENSIVE_WEIGHT * ownLines);
  return Math.fround(Math.fround(weighted + ownStrategy) - opponent);
}

export function scoreLeaf(leaves, leafIndex) {
  const offset = leafIndex * LEAF_WORDS;
  let xLines = 0;
  let oLines = 0;
  for (let start = 0; start < lines.length; start += 4) {
    let x = 0;
    let o = 0;
    let imminent = false;
    for (let index = start; index < start + 4; index++) {
      const cell = tables[index];
      const column = leaves[offset + Math.floor(cell / ROWS)];
      const row = cell % ROWS;
      const piece = pieceAt(column, row);
      x += Number(piece === 1);
      o += Number(piece === 2);
      imminent ||= row === (column >>> 12);
    }
    if (o === 0) xLines += lineScore(x, imminent);
    if (x === 0) oLines += lineScore(o, imminent);
  }

  let xOdd = 0;
  let xEven = 0;
  let xDefault = 0;
  let oOdd = 0;
  let oEven = 0;
  let oDefault = 0;
  for (let col = 0; col < COLUMNS; col++) {
    const column = leaves[offset + col];
    for (let row = 0; row < (column >>> 12); row++) {
      const odd = (col + row) % 2;
      const value = tables[lines.length + col * ROWS + row];
      if (pieceAt(column, row) === 1) {
        xOdd += odd;
        xEven += 1 - odd;
        xDefault += value;
      } else {
        oOdd += odd;
        oEven += 1 - odd;
        oDefault += value;
      }
    }
  }
  return scoreTotals(leaves[offset + COLUMNS], xLines, oLines,
    strategy(xOdd, xEven, xDefault), strategy(oOdd, oEven, oDefault));
}
