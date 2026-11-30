import { GameController, type GameStatus, type GameView } from "../game/controller.js";
import { isColumn } from "../game/rules.js";
import { SEARCH_BUDGET_MS } from "../game/search-protocol.js";
import { WorkerSearchClient } from "../game/worker-client.js";
import { BoardView } from "./board-view.js";
import { bindColorMode } from "./color-mode.js";
import { DebugView } from "./debug-view.js";

function element<K extends keyof HTMLElementTagNameMap>(id: string, tag: K): HTMLElementTagNameMap[K] {
  const node = document.querySelector(tag + "#" + id);
  if (!node) throw new Error(`Missing ${tag}#${id}`);
  // The tag selector checks the runtime element type.
  return node as HTMLElementTagNameMap[K];
}

bindColorMode(element("mode-toggle", "div"));
const newGameButton = element("new-game", "button");
const newGameLabel = newGameButton.textContent;
const restartButton = element("restart-game", "button");
const settingsToggle = element("game-settings-toggle", "button");
const mobileDebugToggle = element("mobile-debug-toggle", "button");
const retryButton = element("retry-search", "button");
const depth = element("depth", "select");
const aiFirst = element("ai-first-toggle", "input");
const timeLimit = element("search-time-limit", "input");
const timeLimitHelp = element("search-time-limit-help", "small");
const settings = element("settings-row", "div");
const status = element("status", "span");
const statusText = element("status-text", "span");
const initialStatus = statusText.textContent;
const spinner = element("spinner", "span");
const stats = element("stats", "span");
const debug = element("debug-mode", "input");
const debugView = new DebugView(element("debug-panel", "div"), element("ai-strip-scores", "div"));
const controller = new GameController(new WorkerSearchClient(), render);
const boardElement = element("board", "div");
boardElement.tabIndex = -1;
let inputReady = false;
let revision = -1;
let renderVersion = 0;
let pendingDrop: Promise<void> | null = null;
const board = new BoardView(boardElement, column => {
  if (inputReady) controller.play(column);
});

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

function renderControls(kind: GameStatus["kind"]): void {
  const active = isActive(kind);
  newGameButton.disabled = false;
  newGameButton.textContent = active ? "Resign" : newGameLabel;
  newGameButton.classList.toggle("game-active", active);
  settings.classList.toggle("locked", active);
  depth.disabled = aiFirst.disabled = timeLimit.disabled = active;
  retryButton.hidden = kind !== "error";
  restartButton.hidden = !active;
}

function renderStatus(game: GameView): void {
  const { kind } = game.status;
  statusText.textContent = statusMessage(game.status);
  spinner.classList.toggle("active", kind === "computer");
  status.classList.toggle("win", kind === "win" && game.status.winner === "human");
  status.classList.toggle("lose", kind === "win" && game.status.winner === "computer");
  stats.textContent = game.search ? `${game.search.evaluations.toLocaleString()} positions` : "";
  debugView.render(game.search, Number(depth.value));
}

function render(game: GameView): void {
  const version = ++renderVersion;
  if (revision !== game.revision) {
    revision = game.revision;
    board.cancelDrop();
    pendingDrop = null;
  }
  inputReady = false;
  board.lock();
  const finished = game.status.kind === "win" || game.status.kind === "draw";
  if (finished) newGameButton.disabled = true;
  else renderControls(game.status.kind);

  const present = () => {
    if (version !== renderVersion) return;
    const drop = board.paint(game);
    pendingDrop = drop;
    // Search can start while the human token falls. The reply waits for its turn to render.
    if (game.status.kind === "computer") renderStatus(game);
    const finish = () => {
      if (version !== renderVersion) return;
      pendingDrop = null;
      board.finish(game);
      if (finished) renderControls(game.status.kind);
      inputReady = game.status.kind === "human";
      if (game.status.kind !== "computer") renderStatus(game);
    };
    if (drop) void drop.then(finish);
    else finish();
  };

  if (pendingDrop) void pendingDrop.then(present);
  else present();
}

function startGame(): void {
  controller.newGame(aiFirst.checked, Number(depth.value), timeLimit.checked);
  boardElement.focus({ preventScroll: true });
}

newGameButton.addEventListener("click", () => {
  if (isActive(controller.view.status.kind)) controller.resign();
  else startGame();
});
restartButton.addEventListener("click", startGame);
settingsToggle.addEventListener("click", () => {
  settingsToggle.setAttribute("aria-expanded", String(settingsToggle.getAttribute("aria-expanded") !== "true"));
});
retryButton.addEventListener("click", () => controller.retry());
aiFirst.addEventListener("change", () => {
  element("label-you", "span").classList.toggle("active", !aiFirst.checked);
  element("label-ai", "span").classList.toggle("active", aiFirst.checked);
});
function showTimeLimit(): void {
  timeLimitHelp.textContent = timeLimit.checked
    ? `${SEARCH_BUDGET_MS / 1_000} s per AI move`
    : "Searches to the selected depth";
}
timeLimit.addEventListener("change", showTimeLimit);
showTimeLimit();

function showDebug(): void {
  debugView.setVisible(debug.checked);
  mobileDebugToggle.setAttribute("aria-expanded", String(debug.checked));
}
debug.addEventListener("change", showDebug);
mobileDebugToggle.addEventListener("click", () => {
  debug.checked = !debug.checked;
  showDebug();
});
showDebug();
document.addEventListener("keydown", event => {
  if (event.defaultPrevented || event.ctrlKey || event.metaKey || event.altKey ||
      event.target instanceof HTMLSelectElement) return;

  if (event.key.toLowerCase() === "n") {
    event.preventDefault();
    if (!event.repeat) startGame();
    return;
  }

  if (!inputReady || (event.target instanceof HTMLElement && event.target.closest("input, button"))) return;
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
