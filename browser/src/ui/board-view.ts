import type { GameView } from "../game/controller.js";
import { COLUMNS, HEIGHT, WIDTH, isColumn, type Cell, type Column } from "../game/rules.js";

export class BoardView {
  private readonly cells: HTMLDivElement[] = [];
  private readonly columns = new Map<Column, HTMLElement>();
  private previousCells: readonly Cell[] = [];
  private revision = -1;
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
        cell.addEventListener("animationend", () => cell.classList.remove("dropping"));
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
      element.addEventListener("click", () => this.play(column));
      element.addEventListener("keydown", event => {
        if (event.key !== "Enter" && event.key !== " ") return;
        event.preventDefault();
        this.play(column);
      });
    }
  }

  render(game: GameView): void {
    if (this.revision !== game.revision && game.cells.every(piece => piece === 0)) {
      this.selected = 3;
      this.previousCells = [];
    }
    this.revision = game.revision;

    const winningLine = game.status.kind === "win" ? game.status.line : undefined;
    this.board.classList.toggle("input-locked", game.status.kind !== "human");
    for (const [index, cell] of this.cells.entries()) {
      const piece = game.cells[index];
      if (piece !== this.previousCells[index]) {
        cell.className = "cell";
        if (piece) {
          const row = index % HEIGHT;
          cell.style.setProperty("--drop-distance", `${-(HEIGHT - row) * 58}px`);
          cell.classList.add(piece === game.humanPiece ? "player" : "ai", "dropping");
        }
      }
      cell.classList.toggle("winning", winningLine?.includes(index) ?? false);
    }
    this.previousCells = game.cells;
    this.renderColumns(game.legalColumns);
  }

  selectAdjacent(offset: number, legalColumns: readonly Column[]): void {
    const column = Math.max(0, Math.min(WIDTH - 1, this.selected + offset));
    if (isColumn(column)) this.selected = column;
    this.renderColumns(legalColumns);
  }

  playSelected(): void {
    this.play(this.selected);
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
