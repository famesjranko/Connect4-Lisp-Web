import { GameController, type GameStatus, type GameView, type SearchStats } from "../game/controller.js";
import { isColumn } from "../game/rules.js";
import { SEARCH_BUDGET_MS } from "../game/search-protocol.js";
import { WorkerSearchClient } from "../game/worker-client.js";
import { BoardView } from "./board-view.js";

function element<K extends keyof HTMLElementTagNameMap>(id: string, tag: K): HTMLElementTagNameMap[K] {
  const node = document.querySelector(tag + "#" + id);
  if (!node) throw new Error(`Missing ${tag}#${id}`);
  // The tag selector checks the runtime element type.
  return node as HTMLElementTagNameMap[K];
}

const newGameButton = element("new-game", "button");
const newGameLabel = newGameButton.textContent;
const retryButton = element("retry-search", "button");
const depth = element("depth", "select");
const aiFirst = element("ai-first-toggle", "input");
const settings = element("settings-row", "div");
const status = element("status", "span");
const statusText = element("status-text", "span");
const initialStatus = statusText.textContent;
const spinner = element("spinner", "span");
const stats = element("stats", "span");
const debug = element("debug-mode", "input");
const debugPanel = element("debug-panel", "div");
const debugDepth = element("dbg-depth", "span");
const debugTime = element("dbg-time", "span");
const debugRoundTrip = element("dbg-round-trip", "span");
const debugScore = element("dbg-score", "span");
const debugReason = element("dbg-reason", "span");
const debugChose = element("dbg-chose", "span");

const controller = new GameController(new WorkerSearchClient(), render);
const boardElement = element("board", "div");
boardElement.tabIndex = -1;
const board = new BoardView(boardElement, column => controller.play(column));

function isActive(kind: GameStatus["kind"]): boolean {
  return kind === "human" || kind === "computer" || kind === "error";
}

function statusMessage(game: GameStatus): string | null {
  switch (game.kind) {
    case "idle": return initialStatus;
    case "human": return "Your turn";
    case "computer": return "AI thinking...";
    case "win": return game.winner === "human" ? "You win!" : "AI wins";
    case "draw": return "Draw";
    case "resigned": return "Game resigned. Start a new game.";
    case "error": return `Search failed. ${game.message}`;
  }
}

function renderSearch(result: SearchStats | null): void {
  stats.textContent = result ? `${result.evaluations.toLocaleString()} positions` : "";
  debugDepth.textContent = result?.completedDepth?.toString() ?? "—";
  debugTime.textContent = result ? `${result.elapsedMs.toFixed(1)} ms` : "—";
  debugRoundTrip.textContent = result ? `${result.roundTripMs.toFixed(1)} ms` : "—";
  debugScore.textContent = result?.score?.toFixed(2) ?? "—";
  debugChose.textContent = result ? `Column ${result.column + 1}` : "—";
  switch (result?.reason) {
    case "depth-limit": debugReason.textContent = "Depth limit"; break;
    case "deadline": debugReason.textContent = `${SEARCH_BUDGET_MS} ms deadline`; break;
    case "fallback": debugReason.textContent = "Legal fallback"; break;
    default: debugReason.textContent = "—";
  }
}

function render(game: GameView): void {
  const { kind } = game.status;
  const active = isActive(kind);
  board.render(game);

  newGameButton.textContent = active ? "Resign" : newGameLabel;
  newGameButton.classList.toggle("game-active", active);
  settings.classList.toggle("locked", active);
  depth.disabled = aiFirst.disabled = active;
  retryButton.hidden = kind !== "error";

  statusText.textContent = statusMessage(game.status);
  spinner.classList.toggle("active", kind === "computer");
  status.classList.toggle("win", kind === "win" && game.status.winner === "human");
  status.classList.toggle("lose", kind === "win" && game.status.winner === "computer");
  renderSearch(game.search);
}

function startGame(): void {
  controller.newGame(aiFirst.checked, Number(depth.value));
  boardElement.focus({ preventScroll: true });
}

newGameButton.addEventListener("click", () => {
  if (isActive(controller.view.status.kind)) controller.resign();
  else startGame();
});
retryButton.addEventListener("click", () => controller.retry());
aiFirst.addEventListener("change", () => {
  element("label-you", "span").classList.toggle("active", !aiFirst.checked);
  element("label-ai", "span").classList.toggle("active", aiFirst.checked);
});
debug.addEventListener("change", () => {
  debugPanel.style.display = debug.checked ? "block" : "none";
});
document.addEventListener("keydown", event => {
  if (event.defaultPrevented || event.ctrlKey || event.metaKey || event.altKey) return;

  if (event.key.toLowerCase() === "n") {
    event.preventDefault();
    if (!event.repeat) startGame();
    return;
  }

  if (event.target instanceof HTMLElement && event.target.closest("select, input, button")) return;
  const { legalColumns } = controller.view;
  if (legalColumns.length === 0) return;
  if (/^[1-7]$/.test(event.key)) {
    const column = Number(event.key) - 1;
    if (isColumn(column)) controller.play(column);
  } else if (event.key === "ArrowLeft" || event.key === "ArrowRight") {
    event.preventDefault();
    board.selectAdjacent(event.key === "ArrowLeft" ? -1 : 1, legalColumns);
  } else if (event.key === "Enter" || event.key === " ") {
    event.preventDefault();
    board.playSelected();
  }
});
window.addEventListener("pagehide", () => controller.leave());
render(controller.view);
