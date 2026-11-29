import type { SearchStats } from "../game/controller.js";
import { WIN_SCORE, type ColumnScore } from "../game/search-diagnostics.js";
import type { Column } from "../game/rules.js";

function columnsLabel(columns: readonly Column[]): string {
  if (columns.length === 0) return "None";
  const label = columns.length === 1 ? "Column" : "Columns";
  return `${label} ${columns.map(column => column + 1).join(", ")}`;
}

function scoreLabel(row: ColumnScore): string {
  if (!("score" in row)) return row.kind === "full" ? "Full" : "—";
  if (row.kind === "upper-bound") {
    const bound = Math.abs(row.score) >= 10_000 ? `${Math.ceil(row.score / 1_000)}k` : Math.ceil(row.score);
    return `≤${bound}`;
  }
  if (row.score === WIN_SCORE) return "WIN";
  if (row.score === -WIN_SCORE) return "LOSS";
  return Number.isInteger(row.score) ? String(row.score) : row.score.toFixed(1);
}

export class DebugView {
  private readonly scores: readonly HTMLElement[];
  private readonly boundNote: HTMLElement;
  private readonly evaluations: HTMLElement;

  constructor(private readonly panel: HTMLElement) {
    this.scores = [...panel.querySelectorAll<HTMLElement>("#dbg-scores .score")];
    const note = panel.querySelector<HTMLElement>("#dbg-bound-note");
    if (!note) throw new Error("Missing column score legend");
    this.boundNote = note;

    this.evaluations = document.createElement("p");
    this.evaluations.className = "debug-evaluations";
    panel.append(this.evaluations);
  }

  setVisible(visible: boolean): void {
    this.panel.style.display = visible ? "block" : "none";
  }

  render(result: SearchStats | null, cap: number): void {
    const write = (id: string, value: string) => {
      const field = this.panel.querySelector(`#${id}`);
      if (field) field.textContent = value;
    };

    const diagnostics = result?.diagnostics;
    write("dbg-depth", result?.completedDepth ? `${result.completedDepth} of ${cap}` : "—");
    write("dbg-win", diagnostics ? columnsLabel(diagnostics.instantWins) : "—");
    write("dbg-block", diagnostics ? columnsLabel(diagnostics.threats) : "—");
    write("dbg-chose", result ? `Column ${result.column + 1}` : "—");
    write("dbg-time", result ? `${result.elapsedMs.toFixed(1)} ms` : "—");
    write("dbg-round-trip", result ? `${result.roundTripMs.toFixed(1)} ms` : "—");
    write("dbg-reason", result ? completionLabel(result.reason) : "—");
    this.evaluations.textContent = result ? `${result.evaluations.toLocaleString()} positions evaluated` : "";
    this.boundNote.hidden = !diagnostics?.columns.some(row => row.kind === "upper-bound");

    for (const [column, field] of this.scores.entries()) {
      const row = diagnostics?.columns.find(row => row.column === column);
      field.textContent = row ? scoreLabel(row) : "—";
      field.classList.toggle("best", result?.column === column);
      field.classList.toggle("x", row?.kind === "full");
      field.title = row?.kind === "upper-bound" ? `Upper bound ${row.score}` : "";
    }
  }
}

function completionLabel(reason: SearchStats["reason"]): string {
  switch (reason) {
    case "immediate-win": return "Instant win";
    case "immediate-block": return "Immediate block";
    case "depth-limit": return "Depth limit";
    case "deadline": return "Time limit";
    case "fallback": return "Legal move · no depth completed";
  }
}
