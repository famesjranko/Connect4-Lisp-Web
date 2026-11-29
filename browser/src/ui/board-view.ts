import type { GameView } from "../game/controller.js";
import { COLUMNS, HEIGHT, isColumn, type Cell, type Column } from "../game/rules.js";

export class BoardView {
  private readonly cells: HTMLDivElement[] = [];
  private readonly columns = new Map<Column, HTMLElement>();
  private previousCells: readonly Cell[] = [];
  private revision = -1;
  private dropVersion = 0;
  private selected: Column = 3;

  constructor(
    private readonly board: HTMLElement,
    private readonly play: (column: Column) => void,
  ) {
    for (let row = HEIGHT - 1; row >= 0; row--) {
      for (const column of COLUMNS) {
        const cell = document.createElement("div");
        cell.className = "cell";
        cell.addEventListener("click", () => this.play(column));
        this.cells[column * HEIGHT + row] = cell;
        this.board.append(cell);
      }
    }
    for (const element of document.querySelectorAll<HTMLElement>(".col-num[data-col]")) {
      const column = Number(element.dataset.col);
      if (!isColumn(column)) continue;
      this.columns.set(column, element);
      element.setAttribute("role", "button");
      element.setAttribute("aria-label", `Drop in column ${column + 1}`);
      element.addEventListener("focus", () => this.select(column));
      element.addEventListener("click", () => this.play(column));
      element.addEventListener("keydown", event => {
        if (event.key !== "Enter" && event.key !== " ") return;
        event.preventDefault();
        this.play(column);
      });
    }
  }

  lock(): void {
    this.board.classList.add("input-locked");
    this.renderColumns([]);
  }

  cancelDrop(): void {
    this.dropVersion++;
    for (const cell of this.cells) cell.classList.remove("dropping");
  }

  paint(game: GameView): Promise<void> | null {
    if (this.revision !== game.revision && game.cells.every(piece => piece === 0)) {
      this.selected = 3;
      this.previousCells = [];
    }
    this.revision = game.revision;
    const dropVersion = ++this.dropVersion;
    const dropped: HTMLElement[] = [];
    for (const [index, cell] of this.cells.entries()) {
      const piece = game.cells[index];
      cell.classList.remove("winning");
      if (piece === this.previousCells[index]) continue;

      cell.className = "cell";
      if (!piece) continue;
      cell.classList.add(piece === game.humanPiece ? "player" : "ai");
      if (game.status.kind === "resigned") continue;

      const dropDistance = this.board.getBoundingClientRect().top - cell.getBoundingClientRect().bottom;
      cell.style.setProperty("--drop-distance", `${dropDistance}px`);
      cell.classList.add("dropping");
      dropped.push(cell);
    }
    this.previousCells = game.cells;

    const animations = dropped.flatMap(cell =>
      cell.getAnimations().filter(animation => animation instanceof CSSAnimation)
    );
    const settle = () => {
      if (dropVersion === this.dropVersion) {
        for (const cell of dropped) cell.classList.remove("dropping");
      }
    };
    if (animations.length === 0) {
      settle();
      return null;
    }
    return Promise.allSettled(animations.map(animation => animation.finished)).then(settle);
  }

  finish(game: GameView): void {
    if (game.status.kind === "win") {
      for (const index of game.status.line) this.cells[index]?.classList.add("winning");
    }
    this.board.classList.toggle("input-locked", game.status.kind !== "human");
    this.renderColumns(game.legalColumns);
  }

  selectAdjacent(offset: -1 | 1, legalColumns: readonly Column[]): void {
    for (let column = this.selected + offset; isColumn(column); column += offset) {
      if (!legalColumns.includes(column)) continue;

      const moveFocus = this.columns.get(this.selected) === document.activeElement;
      this.select(column);
      if (moveFocus) this.columns.get(column)?.focus({ preventScroll: true });
      return;
    }
  }

  playSelected(): void {
    this.play(this.selected);
  }

  private select(column: Column): void {
    if (column === this.selected) return;
    this.columns.get(this.selected)?.classList.remove("selected");
    this.selected = column;
    const element = this.columns.get(column);
    if (element?.getAttribute("aria-disabled") === "false") element.classList.add("selected");
  }

  private renderColumns(legalColumns: readonly Column[]): void {
    for (const [column, element] of this.columns) {
      const enabled = legalColumns.includes(column);
      element.classList.toggle("selected", enabled && column === this.selected);
      element.setAttribute("aria-disabled", String(!enabled));
      element.tabIndex = enabled ? 0 : -1;
    }
  }
}
