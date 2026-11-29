import type { TimedResult } from "./engine.js";
import { CAPACITY, isColumn, type Column } from "./rules.js";

export const MAX_DEPTH = 10;
export const SEARCH_BUDGET_MS = 250;

export interface SearchIdentity {
  readonly requestId: number;
  readonly revision: number;
}

export interface SearchRequest extends SearchIdentity {
  readonly moves: readonly Column[];
  readonly maxDepth: number;
  readonly budgetMs: number;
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
  if (!isNonnegativeFinite(budgetMs) || budgetMs > SEARCH_BUDGET_MS) throw new RangeError("Invalid time budget");
  return { ...identity, moves: columns, maxDepth, budgetMs };
}

function readResult(value: unknown): TimedResult {
  if (!isRecord(value)) throw new TypeError("Invalid computer search result");
  const { column, score, evaluations, elapsedMs, completedDepth, reason } = value;
  if (!isColumn(column) || !isNonnegativeFinite(elapsedMs) ||
      !isNonnegativeFinite(evaluations) || !Number.isSafeInteger(evaluations)) {
    throw new TypeError("Invalid computer search metrics");
  }
  const metrics = { column, evaluations, elapsedMs };
  if (reason === "fallback" && score === null && completedDepth === null) {
    return { ...metrics, reason, score, completedDepth };
  }
  if ((reason === "deadline" || reason === "depth-limit") &&
      typeof score === "number" && Number.isFinite(score) && isPositiveInteger(completedDepth)) {
    return { ...metrics, reason, score, completedDepth };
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
