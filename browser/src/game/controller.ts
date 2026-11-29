import type { TimedResult } from "./engine.js";
import { CAPACITY, isColumn, legalColumns, playerName, replay, type Cell, type Column, type Line, type Piece } from "./rules.js";
import { MAX_DEPTH, SEARCH_BUDGET_MS, type SearchRequest } from "./search-protocol.js";
import type { SearchClient } from "./worker-client.js";

export type GameStatus =
  | { readonly kind: "idle" | "human" | "computer" | "draw" | "resigned" }
  | { readonly kind: "win"; readonly winner: "human" | "computer"; readonly line: Line }
  | { readonly kind: "error"; readonly message: string };

export type SearchStats = TimedResult & { readonly roundTripMs: number };

export interface GameView {
  readonly revision: number;
  readonly status: GameStatus;
  readonly cells: readonly Cell[];
  readonly legalColumns: readonly Column[];
  readonly humanPiece: Piece;
  readonly search: SearchStats | null;
}

export class GameController {
  private history: readonly Column[] = [];
  private position = replay(this.history);
  private humanPiece: Piece = 1;
  private status: GameStatus = { kind: "idle" };
  private stats: SearchStats | null = null;
  private pending: SearchRequest | undefined;
  private revision = 0;
  private requestId = 0;
  private maxDepth = MAX_DEPTH;
  private budgetMs: number | null = SEARCH_BUDGET_MS;

  constructor(
    private readonly client: SearchClient,
    private readonly render: (game: GameView) => void,
  ) {}

  get view(): GameView {
    const cells = Array.from({ length: CAPACITY }, (_, index): Cell => {
      const value = this.position.board.cells[index];
      return value === 1 || value === -1 ? value : 0;
    });
    return {
      revision: this.revision,
      status: this.status,
      cells,
      legalColumns: this.status.kind === "human" ? legalColumns(this.position) : [],
      humanPiece: this.humanPiece,
      search: this.stats,
    };
  }

  newGame(aiFirst: boolean, maxDepth: number, timeLimit = true): void {
    if (!Number.isSafeInteger(maxDepth) || maxDepth < 1 || maxDepth > MAX_DEPTH) {
      throw new RangeError("Invalid depth cap");
    }
    this.cancel();
    this.history = [];
    this.position = replay(this.history);
    this.humanPiece = aiFirst ? -1 : 1;
    this.maxDepth = maxDepth;
    this.budgetMs = timeLimit ? SEARCH_BUDGET_MS : null;
    this.stats = null;
    this.advance();
  }

  play(column: number): void {
    if (this.status.kind !== "human" || !isColumn(column) || !legalColumns(this.position).includes(column)) return;
    this.commit(column);
  }

  retry(): void {
    if (this.status.kind === "error") this.advance();
  }

  resign(): void {
    if (this.status.kind !== "human" && this.status.kind !== "computer" && this.status.kind !== "error") return;
    this.cancel();
    this.status = { kind: "resigned" };
    this.render(this.view);
  }

  leave(): void {
    const wasSearching = this.pending !== undefined;
    this.cancel();
    if (wasSearching) {
      this.status = { kind: "error", message: "Computer search was interrupted." };
      this.render(this.view);
    }
  }

  private cancel(): void {
    this.pending = undefined;
    this.revision++;
    this.client.cancel();
  }

  private commit(column: Column): void {
    this.history = [...this.history, column];
    this.position = replay(this.history);
    this.advance();
  }

  private advance(): void {
    const { outcome, turn } = this.position;
    if (outcome.kind === "win") {
      const winner = outcome.winner === playerName(this.humanPiece) ? "human" : "computer";
      this.status = { kind: "win", winner, line: outcome.line };
      this.client.cancel();
    } else if (outcome.kind === "draw") {
      this.status = outcome;
      this.client.cancel();
    } else if (turn === this.humanPiece) {
      this.status = { kind: "human" };
    } else {
      this.status = { kind: "computer" };
      this.pending = {
        requestId: ++this.requestId,
        revision: this.revision,
        moves: this.history,
        maxDepth: this.maxDepth,
        budgetMs: this.budgetMs,
      };
      void this.playComputerMove(this.pending);
    }
    this.render(this.view);
  }

  private async playComputerMove(request: SearchRequest): Promise<void> {
    const start = performance.now();
    let result: TimedResult;
    try {
      result = await this.client.findMove(request);
      if (!this.isCurrent(request)) return;
      if (!legalColumns(this.position).includes(result.column)) throw new Error("Computer returned an illegal move");
    } catch (error) {
      if (!this.isCurrent(request)) return;
      this.pending = undefined;
      this.client.cancel();
      const message = error instanceof Error ? error.message : "Computer search failed";
      this.status = { kind: "error", message };
      this.render(this.view);
      return;
    }

    this.pending = undefined;
    this.stats = { ...result, roundTripMs: performance.now() - start };
    this.commit(result.column);
  }

  private isCurrent(request: SearchRequest): boolean {
    return this.pending === request && this.revision === request.revision && this.status.kind === "computer";
  }
}
