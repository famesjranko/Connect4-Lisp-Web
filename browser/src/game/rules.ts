export const WIDTH = 7;
export const HEIGHT = 6;
export const CAPACITY = WIDTH * HEIGHT;

export const COLUMNS = [0, 1, 2, 3, 4, 5, 6] as const;
export type Column = (typeof COLUMNS)[number];
export const MOVE_ORDER: readonly Column[] = [3, 2, 4, 1, 5, 0, 6];

export type Player = "x" | "o";
export type Piece = 1 | -1;
export type Cell = Piece | 0;
export type Line = readonly [number, number, number, number];

export interface Board {
  readonly cells: Int8Array;
  readonly heights: Uint8Array;
}

export type Outcome =
  | { readonly kind: "playing" }
  | { readonly kind: "win"; readonly winner: Player; readonly line: Line }
  | { readonly kind: "draw" };

export interface Position {
  readonly board: Board;
  readonly turn: Piece;
  readonly outcome: Outcome;
  readonly emptyCells: number;
}

function winningLines(): Line[] {
  const lines: Line[] = [];
  const directions = [[0, 1], [1, 0], [1, 1], [1, -1]] as const;
  for (const [dc, dr] of directions) {
    for (let column = 0; column < WIDTH - 3 * dc; column++) {
      for (let row = Math.max(0, -3 * dr); row < HEIGHT - Math.max(0, 3 * dr); row++) {
        const start = column * HEIGHT + row;
        const step = dc * HEIGHT + dr;
        lines.push([start, start + step, start + 2 * step, start + 3 * step]);
      }
    }
  }
  return lines;
}

export const LINES: readonly Line[] = winningLines();
const LINES_BY_CELL = Array.from({ length: CAPACITY }, (_, index) =>
  LINES.filter(line => line.includes(index))
);

export function isColumn(value: unknown): value is Column {
  return typeof value === "number" && Number.isInteger(value) && value >= 0 && value < WIDTH;
}

export function playerName(piece: Piece): Player {
  return piece === 1 ? "x" : "o";
}

export function opposite(piece: Piece): Piece {
  return piece === 1 ? -1 : 1;
}

export function canDrop(board: Board, column: Column): boolean {
  return board.heights[column] !== HEIGHT;
}

// A legal drop touches only the lines that contain the new piece.
export function drop(board: Board, column: Column, piece: Piece): Line | undefined {
  const { cells, heights } = board;
  const row = heights[column]!;
  const index = column * HEIGHT + row;
  cells[index] = piece;
  heights[column] = row + 1;
  for (const line of LINES_BY_CELL[index]!) {
    const [a, b, c, d] = line;
    if (cells[a] === piece && cells[b] === piece && cells[c] === piece && cells[d] === piece) {
      return line;
    }
  }
}

export function undoDrop(board: Board, column: Column): void {
  const row = board.heights[column]! - 1;
  board.heights[column] = row;
  board.cells[column * HEIGHT + row] = 0;
}

export function legalColumns(position: Position): Column[] {
  if (position.outcome.kind !== "playing") return [];
  return COLUMNS.filter(column => canDrop(position.board, column));
}

export function replay(moves: unknown): Position {
  if (!Array.isArray(moves)) throw new TypeError("moves must be an array of column indices");
  const history: readonly unknown[] = moves;
  const board = { cells: new Int8Array(CAPACITY), heights: new Uint8Array(WIDTH) };
  let turn: Piece = 1;
  let outcome: Outcome = { kind: "playing" };

  for (const [index, column] of history.entries()) {
    if (outcome.kind !== "playing") throw new RangeError(`Move ${index + 1} follows a finished game`);
    if (!isColumn(column)) throw new RangeError(`Move ${index + 1} must be an integer column from 0 to 6`);
    if (!canDrop(board, column)) throw new RangeError(`Move ${index + 1} uses full column ${column}`);

    const line = drop(board, column, turn);
    if (line) outcome = { kind: "win", winner: playerName(turn), line };
    else if (index + 1 === CAPACITY) outcome = { kind: "draw" };
    turn = opposite(turn);
  }
  return { board, turn, outcome, emptyCells: CAPACITY - history.length };
}
