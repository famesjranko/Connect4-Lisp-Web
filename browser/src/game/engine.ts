import { WIN_SCORE, winningColumns, type ColumnScore, type SearchDiagnostics } from "./search-diagnostics.js";
import {
  CAPACITY, HEIGHT, LINES, MOVE_ORDER, canDrop, drop, opposite, replay, undoDrop,
  type Board, type Column, type Piece, type Player, type Position,
} from "./rules.js";

export interface SearchResult {
  column: Column | null;
  score: number;
  evaluations: number;
}

interface SearchMetrics {
  readonly column: Column;
  readonly evaluations: number;
  readonly elapsedMs: number;
  readonly diagnostics: SearchDiagnostics;
}

export type TimedResult = SearchMetrics & (
  | { readonly reason: "depth-limit" | "deadline"; readonly score: number; readonly completedDepth: number }
  | { readonly reason: "immediate-win"; readonly score: typeof WIN_SCORE; readonly completedDepth: null }
  | { readonly reason: "immediate-block" | "fallback"; readonly score: null; readonly completedDepth: null }
);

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

function strategy(cells: Int8Array, player: Piece): number {
  let pieces = 0;
  let a = 0;
  let fallback = 0;
  for (let index = 0; index < CAPACITY; index++) {
    if (cells[index] === player) {
      pieces++;
      a += STRATEGY_A[index]!;
      fallback += DEFAULT_VALUES[index]!;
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

export function evaluate(moves: readonly number[], player: Player): number {
  if (player !== "x" && player !== "o") {
    throw new TypeError('player must be "x" or "o"');
  }
  const { board, outcome } = replay(moves);
  if (outcome.kind === "win") return outcome.winner === player ? WIN_SCORE : -WIN_SCORE;
  if (outcome.kind === "draw") return 0;
  return heuristic(board, player === "x" ? 1 : -1);
}

interface Traversal {
  evaluations: number;
  checkDeadline?: () => void;
}

function searchDepth(
  { board, turn, emptyCells, outcome }: Position,
  depth: number,
  traversal: Traversal,
  rootScores?: ColumnScore[],
): { column: Column | null; score: number } {
  let column: Column | null = null;

  function negamax(player: Piece, empty: number, lastMoveWon: boolean, alpha: number, beta: number): number {
    traversal.checkDeadline?.();
    const ply = emptyCells - empty;
    if (lastMoveWon || empty === 0 || ply === depth) {
      traversal.evaluations++;
      if (lastMoveWon) return -WIN_SCORE;
      if (empty === 0) return 0;
      return heuristic(board, player);
    }

    const scores = ply === 0 ? rootScores : undefined;
    for (const move of MOVE_ORDER) {
      if (!canDrop(board, move)) {
        scores?.push({ column: move, kind: "full" });
        continue;
      }
      const win = drop(board, move, player);
      let score: number;
      try {
        score = -negamax(opposite(player), empty - 1, win !== undefined, -beta, -alpha);
      } finally {
        undoDrop(board, move);
      }
      if (scores) {
        // A child that fails low may have cut off before proving an exact score.
        const exact = score > alpha || depth === 1 || win !== undefined || empty === 1;
        scores.push({ column: move, kind: exact ? "exact" : "upper-bound", score });
      }
      if (score > alpha) {
        alpha = score;
        if (ply === 0) column = move;
      }
      if (alpha >= beta) break;
    }
    return alpha;
  }

  const score = negamax(turn, emptyCells, outcome.kind === "win", -99_999, 99_999);
  return { column, score: score === 0 ? 0 : score };
}

export function search(moves: readonly number[], depth: number): SearchResult {
  if (!Number.isSafeInteger(depth) || depth < 0) {
    throw new RangeError("depth must be a nonnegative safe integer");
  }
  const traversal: Traversal = { evaluations: 0 };
  return { ...searchDepth(replay(moves), depth, traversal), evaluations: traversal.evaluations };
}

const DEADLINE = Symbol("search deadline");

export function searchWithinBudget(
  moves: readonly number[],
  maxDepth: number,
  budgetMs: number | null,
  now: () => number = () => performance.now(),
): TimedResult {
  if (!Number.isSafeInteger(maxDepth) || maxDepth < 1) {
    throw new RangeError("maxDepth must be a positive safe integer");
  }
  if (budgetMs !== null && (!Number.isFinite(budgetMs) || budgetMs < 0)) {
    throw new RangeError("budgetMs must be finite and nonnegative");
  }

  const start = now();
  const position = replay(moves);
  const fallback = MOVE_ORDER.find(column => canDrop(position.board, column));
  if (position.outcome.kind !== "playing" || fallback === undefined) {
    throw new RangeError("Cannot search for a move in a finished game");
  }

  const instantWins = winningColumns(position.board, position.turn);
  const winningColumn = instantWins[0];
  if (winningColumn !== undefined) {
    const columns = MOVE_ORDER.map((column): ColumnScore => {
      if (instantWins.includes(column)) return { column, kind: "exact", score: WIN_SCORE };
      return { column, kind: canDrop(position.board, column) ? "unsearched" : "full" };
    });
    return {
      reason: "immediate-win", column: winningColumn, score: WIN_SCORE, completedDepth: null,
      evaluations: 0, elapsedMs: now() - start, diagnostics: { columns, instantWins, threats: [] },
    };
  }

  const unsearchedColumns = (): ColumnScore[] => MOVE_ORDER.map(column => ({
    column, kind: canDrop(position.board, column) ? "unsearched" : "full",
  }));
  const threats = winningColumns(position.board, opposite(position.turn));
  const blockingColumn = threats[0];
  if (blockingColumn !== undefined) {
    return {
      reason: "immediate-block", column: blockingColumn, score: null, completedDepth: null,
      evaluations: 0, elapsedMs: now() - start,
      diagnostics: { columns: unsearchedColumns(), instantWins, threats },
    };
  }

  const deadline = budgetMs === null ? null : start + budgetMs;
  const traversal: Traversal = { evaluations: 0 };
  let visits = 0;
  const checkTime = deadline === null ? undefined : () => { if (now() >= deadline) throw DEADLINE; };
  if (checkTime) {
    traversal.checkDeadline = () => {
      // Sample periodically to keep clock reads out of most search nodes.
      if (++visits % 32 === 0) checkTime();
    };
  }
  let completed: { column: Column; score: number; completedDepth: number; columns: ColumnScore[] } | undefined;
  const cap = Math.min(maxDepth, position.emptyCells);
  try {
    checkTime?.();
    // An unlimited search only needs the final depth.
    for (let depth = budgetMs === null ? cap : 1; depth <= cap; depth++) {
      const columns: ColumnScore[] = [];
      const { column, score } = searchDepth(position, depth, traversal, columns);
      checkTime?.();
      if (column === null) throw new Error("Search returned no move for a playable position");
      completed = { column, score, completedDepth: depth, columns };
    }
  } catch (error) {
    if (error !== DEADLINE) throw error;
  }

  const metrics = { evaluations: traversal.evaluations, elapsedMs: now() - start };
  if (completed) {
    const { columns, ...result } = completed;
    const reason = result.completedDepth === cap ? "depth-limit" : "deadline";
    return { ...result, ...metrics, diagnostics: { columns, instantWins, threats }, reason };
  }
  return {
    column: fallback, score: null, completedDepth: null, ...metrics,
    diagnostics: { columns: unsearchedColumns(), instantWins, threats }, reason: "fallback",
  };
}
