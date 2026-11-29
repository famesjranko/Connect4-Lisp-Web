export type Player = "x" | "o";

export interface SearchResult {
  column: number | null;
  score: number;
  evaluations: number;
}

type Piece = 1 | -1;

interface Board {
  cells: Int8Array;
  heights: Uint8Array;
}

const WIDTH = 7;
const HEIGHT = 6;
const CAPACITY = WIDTH * HEIGHT;
const MOVE_ORDER = [3, 2, 4, 1, 5, 0, 6];
const WIN_SCORE = 50_000;
const DEFENSIVE_WEIGHT = Math.fround(1.91000008);

const DEFAULT_VALUES = [
  1, 1, 1, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  3, 3, 3, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  2, 1, 1, 1, 1, 1,
  1, 1, 1, 1, 1, 1,
];

// The Lisp strategy A template selects cells where column + row is odd.
const STRATEGY_A = DEFAULT_VALUES.map((_, index) =>
  (Math.floor(index / HEIGHT) + index % HEIGHT) % 2
);

function winningLines(): number[][] {
  const lines: number[][] = [];
  for (const [dc, dr] of [[0, 1], [1, 0], [1, 1], [1, -1]]) {
    for (let col = 0; col < WIDTH - 3 * dc; col++) {
      for (let row = Math.max(0, -3 * dr); row < HEIGHT - Math.max(0, 3 * dr); row++) {
        const start = col * HEIGHT + row;
        const step = dc * HEIGHT + dr;
        lines.push([start, start + step, start + 2 * step, start + 3 * step]);
      }
    }
  }
  return lines;
}

const LINES = winningLines();
const LINES_BY_CELL = DEFAULT_VALUES.map((_, index) => LINES.filter(line => line.includes(index)));

function opposite(piece: Piece): Piece {
  return piece === 1 ? -1 : 1;
}

function play(board: Board, column: number, piece: Piece): boolean {
  const { cells, heights } = board;
  const index = column * HEIGHT + heights[column];
  cells[index] = piece;
  heights[column]++;
  for (const [a, b, c, d] of LINES_BY_CELL[index]) {
    if (cells[a] === piece && cells[b] === piece && cells[c] === piece && cells[d] === piece) {
      return true;
    }
  }
  return false;
}

function undo(board: Board, column: number): void {
  board.heights[column]--;
  board.cells[column * HEIGHT + board.heights[column]] = 0;
}

function replay(moves: number[]): { board: Board; turn: Piece; won: boolean } {
  if (!Array.isArray(moves)) {
    throw new TypeError("moves must be an array of column indices");
  }
  const board = { cells: new Int8Array(CAPACITY), heights: new Uint8Array(WIDTH) };
  let turn: Piece = 1;
  let won = false;
  for (const [index, column] of moves.entries()) {
    if (won || index === CAPACITY) {
      throw new RangeError(`Move ${index + 1} follows a finished game`);
    }
    if (!Number.isInteger(column) || column < 0 || column >= WIDTH) {
      throw new RangeError(`Move ${index + 1} must be an integer column from 0 to 6`);
    }
    if (board.heights[column] === HEIGHT) {
      throw new RangeError(`Move ${index + 1} uses full column ${column}`);
    }
    won = play(board, column, turn);
    turn = opposite(turn);
  }
  return { board, turn, won };
}

function strategy(cells: Int8Array, player: Piece): number {
  let pieces = 0;
  let a = 0;
  let fallback = 0;
  for (let index = 0; index < CAPACITY; index++) {
    if (cells[index] === player) {
      pieces++;
      a += STRATEGY_A[index];
      fallback += DEFAULT_VALUES[index];
    }
  }
  const b = pieces - a;
  if (a - b > 3) return a;
  if (b - a > 3) return b;
  return fallback;
}

function heuristic({ cells, heights }: Board, player: Piece): number {
  let ownThreats = 0;
  let opposingThreats = 0;
  for (const line of LINES) {
    let own = 0;
    let opposing = 0;
    let playable = false;
    for (const index of line) {
      const cell = cells[index];
      if (cell === player) {
        own++;
      } else if (cell !== 0) {
        opposing++;
      } else if (heights[Math.floor(index / HEIGHT)] === index % HEIGHT) {
        playable = true;
      }
    }
    if ((own && opposing) || own + opposing < 2) continue;

    const count = own + opposing;
    let score = 0;
    if (count === 3) score = playable ? 97 : 9;
    if (count === 2 && playable) score = 3;
    if (own) ownThreats += score;
    else opposingThreats += score;
  }

  // Common Lisp rounds each mixed integer/single-float operation separately.
  const weighted = Math.fround(DEFENSIVE_WEIGHT * ownThreats);
  const ownScore = Math.fround(weighted + strategy(cells, player));
  return Math.fround(ownScore - (opposingThreats + strategy(cells, opposite(player))));
}

export function evaluate(moves: number[], player: Player): number {
  if (player !== "x" && player !== "o") {
    throw new TypeError('player must be "x" or "o"');
  }
  const { board, turn, won } = replay(moves);
  const piece = player === "x" ? 1 : -1;
  if (won) return piece === turn ? -WIN_SCORE : WIN_SCORE;
  if (moves.length === CAPACITY) return 0;
  return heuristic(board, piece);
}

export function search(moves: number[], depth: number): SearchResult {
  if (!Number.isSafeInteger(depth) || depth < 0) {
    throw new RangeError("depth must be a nonnegative safe integer");
  }
  const { board, turn, won } = replay(moves);
  const emptyCells = CAPACITY - moves.length;
  let evaluations = 0;
  let column: number | null = null;

  function negamax(player: Piece, empty: number, lastMoveWon: boolean, alpha: number, beta: number): number {
    const ply = emptyCells - empty;
    if (lastMoveWon || empty === 0 || ply === depth) {
      evaluations++;
      if (lastMoveWon) return -WIN_SCORE;
      if (empty === 0) return 0;
      return heuristic(board, player);
    }

    for (const move of MOVE_ORDER) {
      if (board.heights[move] === HEIGHT) continue;
      const childWon = play(board, move, player);
      const score = -negamax(opposite(player), empty - 1, childWon, -beta, -alpha);
      undo(board, move);
      if (score > alpha) {
        alpha = score;
        if (ply === 0) column = move;
      }
      if (alpha >= beta) break;
    }
    return alpha;
  }

  const score = negamax(turn, emptyCells, won, -99_999, 99_999);
  return { column, score: score === 0 ? 0 : score, evaluations };
}
