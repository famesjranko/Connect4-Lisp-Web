import { WIN_SCORE, type ColumnScore, type SearchDiagnostics } from "./search-diagnostics.js";
import type { TimedResult } from "./engine.js";
import { CAPACITY, WIDTH, isColumn, type Column } from "./rules.js";

export const MAX_DEPTH = 11;
export const SEARCH_BUDGET_MS = 3_000;

export interface SearchIdentity {
  readonly requestId: number;
  readonly revision: number;
}

export interface SearchRequest extends SearchIdentity {
  readonly moves: readonly Column[];
  readonly maxDepth: number;
  readonly budgetMs: number | null;
}

export type SearchReply =
  | (SearchIdentity & { readonly kind: "result"; readonly result: TimedResult })
  | { readonly kind: "error"; readonly identity: SearchIdentity | null; readonly message: string };

function isRecord(value: unknown): value is Record<string, unknown> {
  return value !== null && typeof value === "object";
}

function isPositiveInteger(value: unknown): value is number {
  return typeof value === "number" && Number.isSafeInteger(value) && value > 0;
}

function isNonnegativeFinite(value: unknown): value is number {
  return typeof value === "number" && Number.isFinite(value) && value >= 0;
}

export function readIdentity(value: unknown): SearchIdentity | null {
  if (!isRecord(value)) return null;
  const { requestId, revision } = value;
  return isPositiveInteger(requestId) && isPositiveInteger(revision) ? { requestId, revision } : null;
}

export function readRequest(value: unknown): SearchRequest {
  const identity = readIdentity(value);
  if (!isRecord(value) || !identity) throw new TypeError("Invalid search request identity");
  const { moves, maxDepth, budgetMs } = value;
  if (!Array.isArray(moves) || moves.length > CAPACITY) throw new TypeError("Invalid move history");
  const history: readonly unknown[] = moves;
  const columns = Array.from(history);
  if (!columns.every(isColumn)) throw new TypeError("Invalid column in move history");
  if (!isPositiveInteger(maxDepth) || maxDepth > MAX_DEPTH) throw new RangeError("Invalid depth cap");
  if (budgetMs !== null && (!isNonnegativeFinite(budgetMs) || budgetMs > SEARCH_BUDGET_MS)) {
    throw new RangeError("Invalid time budget");
  }
  return { ...identity, moves: columns, maxDepth, budgetMs };
}

function readColumns(value: unknown): Column[] {
  if (!Array.isArray(value)) throw new TypeError("Invalid tactical columns");
  const columns: readonly unknown[] = value;
  const copy = Array.from(columns);
  if (!copy.every(isColumn) || new Set(copy).size !== copy.length) {
    throw new TypeError("Invalid tactical columns");
  }
  return copy;
}

function readDiagnostics(value: unknown): SearchDiagnostics {
  if (!isRecord(value) || !Array.isArray(value.columns) || value.columns.length !== WIDTH) {
    throw new TypeError("Invalid computer search diagnostics");
  }
  const rows: readonly unknown[] = value.columns;
  const columns: ColumnScore[] = [];
  for (const row of rows) {
    if (!isRecord(row) || !isColumn(row.column)) throw new TypeError("Invalid scored column");
    const { column, kind, score } = row;
    if (kind === "full" || kind === "unsearched") columns.push({ column, kind });
    else if ((kind === "exact" || kind === "upper-bound") && typeof score === "number" && Number.isFinite(score)) {
      columns.push({ column, kind, score });
    } else throw new TypeError("Invalid column score");
  }
  if (new Set(columns.map(row => row.column)).size !== WIDTH) throw new TypeError("Duplicate scored column");
  const instantWins = readColumns(value.instantWins);
  const threats = readColumns(value.threats);
  const full = new Set(columns.filter(row => row.kind === "full").map(row => row.column));
  if ([...instantWins, ...threats].some(column => full.has(column))) {
    throw new TypeError("Tactical column is full");
  }
  return { columns, instantWins, threats };
}

function readResult(value: unknown): TimedResult {
  if (!isRecord(value)) throw new TypeError("Invalid computer search result");
  const { column, score, evaluations, elapsedMs, completedDepth, reason } = value;
  if (!isColumn(column) || !isNonnegativeFinite(elapsedMs) ||
      !isNonnegativeFinite(evaluations) || !Number.isSafeInteger(evaluations)) {
    throw new TypeError("Invalid computer search metrics");
  }
  const diagnostics = readDiagnostics(value.diagnostics);
  const chosen = diagnostics.columns.find(row => row.column === column);
  const metrics = { column, evaluations, elapsedMs, diagnostics };
  if (reason === "immediate-win" && score === WIN_SCORE && completedDepth === null && evaluations === 0 &&
      diagnostics.instantWins[0] === column && diagnostics.threats.length === 0 &&
      diagnostics.columns.every(row => diagnostics.instantWins.includes(row.column)
        ? row.kind === "exact" && row.score === WIN_SCORE
        : row.kind === "unsearched" || row.kind === "full")) {
    return { ...metrics, reason, score, completedDepth };
  }
  if ((reason === "immediate-block" || reason === "fallback") &&
      score === null && completedDepth === null && diagnostics.instantWins.length === 0 &&
      (reason === "immediate-block"
        ? evaluations === 0 && diagnostics.threats[0] === column
        : diagnostics.threats.length === 0) &&
      chosen?.kind === "unsearched" && !diagnostics.columns.some(row => "score" in row)) {
    return { ...metrics, reason, score, completedDepth };
  }
  if ((reason === "deadline" || reason === "depth-limit") && isPositiveInteger(completedDepth) &&
      chosen?.kind === "exact" && chosen.score === score &&
      !diagnostics.columns.some(row => row.kind === "unsearched")) {
    return { ...metrics, reason, score: chosen.score, completedDepth };
  }
  throw new TypeError("Invalid computer search completion");
}

export function readReply(value: unknown): SearchReply {
  if (isRecord(value)) {
    if (value.kind === "error" && typeof value.message === "string") {
      const identity = readIdentity(value.identity);
      if (identity || value.identity === null) return { kind: "error", identity, message: value.message };
    }
    const identity = readIdentity(value);
    if (value.kind === "result" && identity) {
      return { kind: "result", ...identity, result: readResult(value.result) };
    }
  }
  throw new TypeError("Invalid computer search reply");
}
