import { MOVE_ORDER, canDrop, drop, undoDrop, type Board, type Column, type Piece } from "./rules.js";

export const WIN_SCORE = 50_000;

export type ColumnScore =
  | { readonly column: Column; readonly kind: "full" | "unsearched" }
  | { readonly column: Column; readonly kind: "exact" | "upper-bound"; readonly score: number };

export interface SearchDiagnostics {
  readonly columns: readonly ColumnScore[];
  readonly instantWins: readonly Column[];
  readonly threats: readonly Column[];
}

export function winningColumns(board: Board, player: Piece): Column[] {
  const columns: Column[] = [];
  for (const column of MOVE_ORDER) {
    if (!canDrop(board, column)) continue;
    const line = drop(board, column, player);
    undoDrop(board, column);
    if (line) columns.push(column);
  }
  return columns;
}
