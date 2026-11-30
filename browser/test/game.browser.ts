import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { createServer } from "node:http";
import { extname, resolve, sep } from "node:path";
import { after, before, test } from "node:test";
import { chromium, type Browser, type Page } from "playwright";

const prefix = "/games/connect4/";
const assets = resolve(import.meta.dirname, "../../../dist/browser");
const mimeTypes: Record<string, string> = {
  ".html": "text/html",
  ".css": "text/css",
  ".js": "text/javascript",
  ".woff2": "font/woff2",
};
let blockWorker = false;
const requests: string[] = [];
const server = createServer(async (request, response) => {
  const path = request.url ?? "";
  requests.push(path);
  const relative = path.slice(prefix.length) || "index.html";
  const file = resolve(assets, relative);
  if (!path.startsWith(prefix) || !file.startsWith(assets + sep) ||
      (blockWorker && relative === "game/worker.js")) {
    response.writeHead(404).end();
    return;
  }
  try {
    const body = await readFile(file);
    response.writeHead(200, { "Content-Type": mimeTypes[extname(file)] ?? "text/plain" }).end(body);
  } catch {
    response.writeHead(404).end();
  }
});

let browser: Browser;
let baseURL: string;
let page: Page;

before(async () => {
  await new Promise<void>(resolve => server.listen(0, "127.0.0.1", resolve));
  const address = server.address();
  assert(address && typeof address !== "string");
  baseURL = `http://127.0.0.1:${address.port}${prefix}`;
  browser = await chromium.launch();
  page = await browser.newPage({ reducedMotion: "reduce" });
  page.setDefaultTimeout(6_000);
});

after(async () => {
  await browser?.close();
  server.close();
});

async function waitForStatus(text: string): Promise<void> {
  await page.waitForFunction(expected => document.querySelector("#status-text")?.textContent === expected, text);
}

async function openGame(): Promise<void> {
  await page.goto(baseURL);
  await page.locator(".cell").last().waitFor();
}

const games = [
  { outcome: "You win!", humanMoves: "41434567", pieces: 15 },
  { outcome: "Draw", humanMoves: "541425625754261131377", pieces: 42 },
];

for (const { outcome, humanMoves, pieces } of games) {
  test(`the static game completes with ${outcome}`, async () => {
    // Given a subpath host that serves only static files and a depth-one opponent.
    requests.length = 0;
    await openGame();
    await page.locator("#depth").selectOption("1");
    await page.locator("#new-game").click();

    // When the player uses the keyboard to complete the fixture game.
    for (const key of humanMoves) {
      await waitForStatus("Your turn");
      await page.keyboard.press(key);
    }
    await waitForStatus(outcome);

    // Then the final board and worker request match the fixture without game API calls.
    assert.equal(await page.locator(".cell.player, .cell.ai").count(), pieces);
    assert.equal(await page.locator(".cell.winning").count(), outcome === "Draw" ? 0 : 4);
    assert(requests.includes(prefix + "game/worker.js"));
    assert.deepEqual(requests.filter(path => !path.startsWith(prefix) && path !== "/favicon.ico"), []);
  });
}

test("an untimed game blocks the player's immediate win and reports the block", async () => {
  // Given a depth-one game with the time limit off and Debug open.
  await openGame();
  await page.locator("#depth").selectOption("1");
  await page.locator("#search-time-limit").uncheck();
  await page.locator("#debug-mode").check();
  await page.locator("#new-game").click();

  // When the player threatens to win on the bottom row in column one.
  for (const key of "4632") {
    await waitForStatus("Your turn");
    await page.keyboard.press(key);
  }
  await waitForStatus("Your turn");

  // Then the AI occupies column one and Debug shows an immediate block.
  assert(await page.locator("#board .cell").nth(35).evaluate(cell => cell.classList.contains("ai")));
  assert.equal(await page.locator("#dbg-chose").textContent(), "Column 1");
  assert.equal(await page.locator("#dbg-reason").textContent(), "Immediate block");
  assert.equal(await page.locator("#dbg-depth").textContent(), "—");
});

test("Tab, Right Arrow, and Enter select and play the same column", async () => {
  // Given a new human-first game with focus on the board.
  await openGame();
  await page.locator("#depth").selectOption("1");
  await page.locator("#new-game").click();
  const selection = () => page.evaluate(() => ({
    focused: document.querySelector(".col-num:focus")?.textContent,
    highlighted: document.querySelector(".col-num.selected")?.textContent,
  }));

  // When the player tabs to column one, moves right, and presses Enter.
  await page.keyboard.press("Tab");
  const afterTab = await selection();
  await page.keyboard.press("ArrowRight");
  const afterArrow = await selection();
  await page.keyboard.press("Enter");
  await waitForStatus("Your turn");

  // Then focus and highlight agree at each step and the token lands in column two.
  const played = await page.locator("#board .cell").evaluateAll(cells =>
    cells.slice(-7).findIndex(cell => cell.classList.contains("player")) + 1
  );
  assert.deepEqual({ afterTab, afterArrow, played }, {
    afterTab: { focused: "1", highlighted: "1" },
    afterArrow: { focused: "2", highlighted: "2" },
    played: 2,
  });
});

test("arrow keys leave a full column and skip it on the way back", async () => {
  // Given a depth-one game where the player fills the focused fourth column with Space.
  await openGame();
  await page.locator("#depth").selectOption("1");
  await page.locator("#new-game").click();
  for (const key of "444") {
    await page.keyboard.press(key);
    await waitForStatus("Your turn");
  }
  const fourth = page.getByRole("button", { name: "Drop in column 4" });
  await fourth.focus();
  await page.keyboard.press("Space");
  await waitForStatus("Your turn");

  // When the player presses Enter on the full column and then moves left and right.
  await page.keyboard.press("Enter");
  const played = await page.locator("#board .cell.player").count();
  await page.keyboard.press("ArrowLeft");
  const afterLeft = await page.locator(".col-num:focus.selected").allTextContents();
  await page.keyboard.press("ArrowRight");
  const afterRight = await page.locator(".col-num:focus.selected").allTextContents();

  // Then the full column stays disabled, Enter adds no token, and focus skips from three to five.
  assert.equal(await fourth.getAttribute("aria-disabled"), "true");
  assert.equal(await fourth.getAttribute("tabindex"), "-1");
  assert.equal(played, 4);
  assert.deepEqual({ afterLeft, afterRight }, { afterLeft: ["3"], afterRight: ["5"] });
});

test("a computer-first game makes a move in a real worker", async () => {
  // Given the static game with the computer set to go first.
  await openGame();
  await page.locator("label.toggle-switch").click();

  // When the player starts the game.
  const worker = page.waitForEvent("worker");
  await page.locator("#new-game").click();
  await waitForStatus("Your turn");

  // Then the worker is loaded below the same URL subpath and the board contains its opening move.
  assert.equal((await worker).url(), baseURL + "game/worker.js");
  assert.equal(await page.locator(".cell.ai").count(), 1);
  assert.equal(await page.locator(".cell.player").count(), 0);
});

test("reset during search leaves an empty board for the next game", async () => {
  // Given an active human-first game with a worker ready to load.
  await openGame();
  await page.locator("#new-game").click();

  // When the player moves and presses N from the Debug control before the worker can reply.
  const statuses = await page.evaluate(() => {
    const status = document.querySelector("#status-text");
    document.dispatchEvent(new KeyboardEvent("keydown", { key: "4" }));
    const before = status?.textContent;
    const debug = document.querySelector<HTMLInputElement>("#debug-mode")!;
    debug.focus();
    debug.dispatchEvent(new KeyboardEvent("keydown", { key: "n", bubbles: true }));
    return [before, status?.textContent];
  });

  // Then input locks during search and the new game can complete its own turn without a stale piece.
  assert.deepEqual(statuses, ["AI thinking...", "Your turn"]);
  assert.equal(await page.locator(".cell.player, .cell.ai").count(), 0);
  await page.keyboard.press("4");
  await waitForStatus("Your turn");
  assert.equal(await page.locator(".cell.player, .cell.ai").count(), 2);
});

test("a failed worker can be retried from the board at the time it failed", async () => {
  // Given a host that temporarily fails to load the worker.
  blockWorker = true;
  try {
    await openGame();

    // When the player moves and then retries after the worker becomes available.
    await page.locator("#new-game").click();
    await page.keyboard.press("4");
    await page.locator("#retry-search").waitFor();
    assert.equal(await page.locator(".cell.player").count(), 1);
    assert.equal(await page.locator(".cell.ai").count(), 0);
    blockWorker = false;
    await page.locator("#retry-search").click();
    await waitForStatus("Your turn");

    // Then the computer completes the original turn and the busy indicator clears.
    assert.equal(await page.locator(".cell.player").count(), 1);
    assert.equal(await page.locator(".cell.ai").count(), 1);
    assert.equal(await page.locator("#spinner.active").count(), 0);
  } finally {
    blockWorker = false;
  }
});

test("a new game searches one move ahead by default", async () => {
  // Given a fresh page with Debug open and the search settings untouched.
  await page.setViewportSize({ width: 1366, height: 768 });
  await openGame();
  await page.locator("#debug-mode").check();

  // When the player opens in the centre and the AI answers.
  await page.locator("#new-game").click();
  await waitForStatus("Your turn");
  await page.keyboard.press("4");
  await waitForStatus("Your turn");

  // Then the AI searched exactly one move deep.
  assert.equal(await page.locator("#depth").inputValue(), "1");
  assert.equal(await page.locator("#dbg-depth").textContent(), "1 of 1");
});

test("the game can be played at desktop and phone widths", async () => {
  for (const width of [1366, 390]) {
    // Given the game at desktop or phone width.
    await page.setViewportSize({ width, height: 844 });
    await openGame();
    if (width === 390) {
      await page.locator("#game-settings-toggle").click();
      const toggle = await page.locator("label.toggle-switch").boundingBox();
      const depth = await page.locator("#depth").boundingBox();
      assert(toggle && depth && toggle.x + toggle.width < depth.x && Math.abs(toggle.y - depth.y) < 20);
    }
    await page.locator("#depth").selectOption("1");

    // When the player starts a game and drops a token from the keyboard.
    await page.locator("#new-game").click();
    await page.keyboard.press("ArrowLeft");
    await page.keyboard.press("Enter");
    await waitForStatus("Your turn");

    // Then the board shows both moves and the page does not scroll sideways.
    assert.equal(await page.locator(".cell.player, .cell.ai").count(), 2, `at ${width}px`);
    assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth), `at ${width}px`);
    // And, at phone width, the colour-mode toggle clears the title and the board sits above New Game.
    if (width === 390) {
      const toggle = await page.locator("#mode-toggle").boundingBox();
      const title = await page.locator("h1").boundingBox();
      assert(toggle && title && title.x + title.width <= toggle.x);
      const board = await page.locator("#board").boundingBox();
      const action = await page.locator("#new-game").boundingBox();
      assert(board && action && board.y + board.height <= action.y);
    }
  }
});

test("the colour mode follows the system setting until the player picks one", async () => {
  for (const colorScheme of ["light", "dark"] as const) {
    // Given a first visit from a system set to light or dark.
    const context = await browser.newContext({ colorScheme });
    try {
      const visitor = await context.newPage();

      // When the game opens.
      await visitor.goto(baseURL);
      await visitor.locator(".cell").last().waitFor();

      // Then the page uses the system mode and the matching button is pressed.
      assert.equal(await visitor.evaluate(() => document.documentElement.dataset.mode), colorScheme);
      assert.equal(await visitor.locator('#mode-toggle [aria-pressed="true"]').getAttribute("data-mode"), colorScheme);
    } finally {
      await context.close();
    }
  }
});

test("a picked colour mode overrides the system setting and survives a reload", async () => {
  // Given a first visit from a system set to dark.
  const context = await browser.newContext({ colorScheme: "dark" });
  try {
    const visitor = await context.newPage();
    await visitor.goto(baseURL);
    await visitor.locator(".cell").last().waitFor();
    const darkText = await visitor.evaluate(() => getComputedStyle(document.body).color);

    // When the player picks Light and reloads the page.
    await visitor.locator('#mode-toggle [data-mode="light"]').click();
    await visitor.reload();
    await visitor.locator(".cell").last().waitFor();

    // Then the page stays light with Light pressed.
    assert.equal(await visitor.evaluate(() => document.documentElement.dataset.mode), "light");
    assert.equal(await visitor.locator('#mode-toggle [aria-pressed="true"]').getAttribute("data-mode"), "light");
    // And the light colours apply.
    assert.equal(await visitor.evaluate(() => getComputedStyle(document.body).color), "rgb(29, 35, 64)");
    assert.notEqual(darkText, "rgb(29, 35, 64)");
  } finally {
    await context.close();
  }
});

test("text on the orange buttons meets 4.5:1 contrast in both colour modes", async () => {
  for (const colorScheme of ["light", "dark"] as const) {
    // Given the game in light or dark mode.
    const context = await browser.newContext({ colorScheme });
    try {
      const visitor = await context.newPage();
      await visitor.goto(baseURL);
      await visitor.locator(".cell").last().waitFor();

      // When the contrast of each button's text against every colour of its gradient is measured.
      const ratios = await visitor.locator('#new-game, #mode-toggle [aria-pressed="true"]').evaluateAll(buttons => {
        const channels = (colour: string) => colour.match(/[\d.]+/g)!.slice(0, 3).map(Number);
        const luminance = (colour: string) => {
          const [r, g, b] = channels(colour).map(value => {
            const c = value / 255;
            return c <= 0.03928 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4;
          });
          return 0.2126 * r! + 0.7152 * g! + 0.0722 * b!;
        };
        return buttons.map(button => {
          const style = getComputedStyle(button);
          const stops = style.backgroundImage.match(/rgba?\([^)]+\)/g) ?? [];
          const text = luminance(style.color);
          return Math.min(...stops.map(stop => {
            const [light, dark] = [text, luminance(stop)].sort((a, b) => b - a);
            return (light! + 0.05) / (dark! + 0.05);
          }));
        });
      });

      // Then both buttons reach at least 4.5:1 on every gradient colour.
      assert.equal(ratios.length, 2);
      for (const ratio of ratios) assert(ratio >= 4.5, `Contrast ${ratio.toFixed(2)}:1 in ${colorScheme} mode`);
    } finally {
      await context.close();
    }
  }
});

/** Lists visible text below WCAG AA contrast: 4.5:1, or 3:1 for large text. Disabled settings are exempt. */
async function lowContrastText(target: Page): Promise<string[]> {
  return target.evaluate(() => {
    type Colour = { r: number; g: number; b: number; a: number };
    const parse = (value: string): Colour => {
      const [r = 0, g = 0, b = 0, a = 1] = (value.match(/[\d.]+/g) ?? []).map(Number);
      return { r, g, b, a };
    };
    const stops = (image: string) => (image.match(/rgba?\([^)]+\)/g) ?? []).map(parse);
    const over = (top: Colour, under: Colour): Colour => ({
      r: top.r * top.a + under.r * (1 - top.a),
      g: top.g * top.a + under.g * (1 - top.a),
      b: top.b * top.a + under.b * (1 - top.a),
      a: 1,
    });
    const luminance = ({ r, g, b }: Colour) => {
      const channel = (value: number) => {
        const c = value / 255;
        return c <= 0.03928 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4;
      };
      return 0.2126 * channel(r) + 0.7152 * channel(g) + 0.0722 * channel(b);
    };
    const ratio = (a: Colour, b: Colour) => {
      const [light, dark] = [luminance(a), luminance(b)].sort((x, y) => y - x);
      return (light! + 0.05) / (dark! + 0.05);
    };
    // Every colour the text can sit on: the page gradient, then each ancestor's fill.
    const backdrops = (element: Element) => {
      const chain: Element[] = [];
      for (let node: Element | null = element; node && node !== document.body; node = node.parentElement) chain.unshift(node);
      let colours = stops(getComputedStyle(document.body).backgroundImage);
      for (const node of chain) {
        const style = getComputedStyle(node);
        if (style.backgroundClip === "text") continue;
        const fills = stops(style.backgroundImage);
        if (fills.length > 0) colours = fills.flatMap(fill => colours.map(base => over(fill, base)));
        const fill = parse(style.backgroundColor);
        if (fill.a > 0) colours = colours.map(base => over(fill, base));
      }
      return colours;
    };
    const failures: string[] = [];
    for (const element of document.querySelectorAll("body *")) {
      const hasText = [...element.childNodes].some(node => node.nodeType === Node.TEXT_NODE && node.textContent?.trim());
      const box = element.getBoundingClientRect();
      if (!hasText || box.width === 0 || box.height === 0) continue;
      if (element.closest(".settings-row.locked .setting-group, .search-time-limit:has(input:disabled)")) continue;
      const style = getComputedStyle(element);
      let opacity = 1;
      for (let node: Element | null = element; node; node = node.parentElement) opacity *= Number(getComputedStyle(node).opacity);
      const size = parseFloat(style.fontSize);
      const large = size >= 24 || (Number(style.fontWeight) >= 700 && size >= 18.66);
      const inks = style.backgroundClip === "text" ? stops(style.backgroundImage) : [parse(style.color)];
      let worst = Infinity;
      for (const ink of inks) {
        for (const backdrop of backdrops(element)) worst = Math.min(worst, ratio(over({ ...ink, a: ink.a * opacity }, backdrop), backdrop));
      }
      if (worst < (large ? 3 : 4.5)) failures.push(`"${element.textContent?.trim().slice(0, 30)}" ${worst.toFixed(2)}:1`);
    }
    return failures;
  });
}

test("all visible text meets WCAG AA contrast in both colour modes", async () => {
  for (const colorScheme of ["light", "dark"] as const) {
    // Given a laptop screen in light or dark mode with Debug open.
    const context = await browser.newContext({ colorScheme, viewport: { width: 1730, height: 857 }, reducedMotion: "reduce" });
    try {
      const visitor = await context.newPage();
      await visitor.goto(baseURL);
      await visitor.locator(".cell").last().waitFor();
      await visitor.locator("#depth").selectOption("3");
      await visitor.locator("#search-time-limit").uncheck();
      await visitor.locator("#debug-mode").check();
      await visitor.locator("#new-game").click();

      // When the player reaches a position with positive, negative, and chosen scores.
      for (const key of "317544") {
        await visitor.waitForFunction(() => document.querySelector("#status-text")?.textContent === "Your turn");
        await visitor.keyboard.press(key);
      }
      await visitor.waitForFunction(() => document.querySelector("#status-text")?.textContent === "Your turn");

      // Then no visible text falls below its contrast target.
      assert.deepEqual(await lowContrastText(visitor), [], `${colorScheme} mode`);
    } finally {
      await context.close();
    }
  }
});

// 1730x857 is the 1903x943 laptop that first showed the overflow, at 110% zoom.
const laptops = [
  { width: 1366, height: 768 },
  { width: 1730, height: 857 },
  { width: 1903, height: 943 },
];

for (const { width, height } of laptops) {
  test(`the board and a filled Debug panel fit side by side at ${width}x${height}`, async () => {
    // Given a laptop screen and an untimed depth-four game with Debug open.
    await page.setViewportSize({ width, height });
    await openGame();
    await page.locator("#depth").selectOption("4");
    await page.locator("#search-time-limit").uncheck();
    await page.locator("#debug-mode").check();
    await page.locator("#new-game").click();

    // When the player moves and the AI answers.
    await waitForStatus("Your turn");
    await page.keyboard.press("4");
    await waitForStatus("Your turn");

    // Then the whole board, the status, and the filled Debug panel are on screen without scrolling.
    const layout = await page.evaluate(() => {
      const box = (selector: string) => document.querySelector(selector)!.getBoundingClientRect();
      return {
        board: box("#board"),
        columns: box(".columns"),
        controls: box(".controls"),
        status: box("#status"),
        debug: box("#debug-panel"),
        menu: box("#mode-toggle"),
        content: [".board-wrapper", "header", ".controls", "#status", ".legend", "#debug-panel"].map(box),
        scrollWidth: document.documentElement.scrollWidth,
      };
    });
    assert(layout.board.top >= 0 && layout.columns.bottom <= height, "Board is off screen");
    assert(layout.status.bottom <= height, "Status is off screen");
    assert(layout.debug.bottom <= height, "Debug is off screen");
    // And the board stays large and sits to the left of the controls.
    assert(layout.board.height >= height * 0.6, `Board is only ${Math.round(layout.board.height)}px tall`);
    assert(layout.board.right <= layout.controls.left, "Board is not beside the controls");
    // And the page does not scroll sideways.
    assert(layout.scrollWidth <= width, "Page scrolls sideways");
    // And the fixed colour-mode toggle covers none of the game content.
    const { menu } = layout;
    const covered = layout.content.some(box =>
      box.left < menu.right && box.right > menu.left && box.top < menu.bottom && box.bottom > menu.top);
    assert(!covered, "Colour-mode toggle covers content");
  });
}

test("Debug shows long score bounds without truncating them in the desktop sidebar", async () => {
  // Given Debug open in the desktop sidebar and an untimed depth-three game.
  await page.setViewportSize({ width: 1366, height: 768 });
  await openGame();
  await page.locator("#depth").selectOption("3");
  await page.locator("#search-time-limit").uncheck();
  await page.locator("#debug-mode").check();
  await page.locator("#new-game").click();

  // When the player reaches a position with a forced loss in one of the searched branches.
  for (const key of "317544") {
    await waitForStatus("Your turn");
    await page.keyboard.press(key);
  }
  await waitForStatus("Your turn");

  // Then the terminal-score bound and the other column scores fit their cells in Debug and the strip.
  const scores = page.locator("#dbg-scores .score, .ai-score");
  assert((await scores.allInnerTexts()).includes("≤-50k"));
  assert(await scores.evaluateAll(fields => fields.every(field => field.scrollWidth <= field.clientWidth)));
});

async function playToMixedScores(): Promise<void> {
  await page.setViewportSize({ width: 1366, height: 768 });
  await openGame();
  await page.locator("#depth").selectOption("3");
  await page.locator("#search-time-limit").uncheck();
  await page.locator("#new-game").click();
  for (const key of "317544") {
    await waitForStatus("Your turn");
    await page.keyboard.press(key);
  }
  await waitForStatus("Your turn");
}

test("the strip under the board shows the AI's last scores with Debug closed", async () => {
  // Given a depth-three game with Debug closed.
  // When the player reaches a position where the AI's column scores differ.
  await playToMixedScores();

  // Then the strip is visible while Debug stays hidden.
  assert.equal(await page.locator("#debug-panel").isVisible(), false);
  assert.equal(await page.locator("#ai-strip-scores").isVisible(), true);
  // And the strip shows the same seven scores as Debug.
  const strip = await page.locator(".ai-score").allTextContents();
  assert.deepEqual(strip, await page.locator("#dbg-scores .score").allTextContents());
  assert(strip.includes("≤-50k"));
  // And it highlights the column the AI chose.
  const chosen = Number((await page.locator("#dbg-chose").textContent())?.replace("Column ", ""));
  assert.equal(await page.locator(".ai-score.best").count(), 1);
  assert.equal(await page.locator(".ai-score").nth(chosen - 1).evaluate(field => field.classList.contains("best")), true);
});

test("scores show green when positive and red when negative", async () => {
  // Given dark mode and a depth-three game.
  await page.emulateMedia({ colorScheme: "dark" });
  try {
    // When the player reaches a position with positive and negative scores and opens Debug.
    await playToMixedScores();
    await page.locator("#debug-mode").check();

    // Then each score except the AI's choice is green above zero and red below it, in the strip and Debug.
    const colours = await page.locator("#dbg-scores .score, .ai-score").evaluateAll(fields => fields
      .filter(field => !field.classList.contains("best"))
      .map(field => [field.textContent ?? "", getComputedStyle(field).color] as const));
    const negative = colours.filter(([text]) => /^≤?-/.test(text));
    const positive = colours.filter(([text]) => /^≤?[1-9]/.test(text));
    assert(negative.length > 0 && positive.length > 0, "Expected both positive and negative scores");
    for (const [text, colour] of negative) assert.equal(colour, "rgb(248, 113, 113)", `${text} is not red`);
    for (const [text, colour] of positive) assert.equal(colour, "rgb(74, 222, 128)", `${text} is not green`);
  } finally {
    await page.emulateMedia({ colorScheme: null });
  }
});

test("mobile Debug stays open and shows the scores for the next completed move", async () => {
  // Given a phone-width game with Debug open while settings remain collapsed.
  await page.setViewportSize({ width: 390, height: 844 });
  await openGame();
  await page.locator("#mobile-debug-toggle").click();
  assert.equal(await page.locator("#settings-row").isVisible(), false);
  await page.locator("#new-game").click();

  // When the player selects a column.
  await page.locator('[data-col="3"]').click();
  await waitForStatus("Your turn");

  // Then Debug shows all seven scores, the chosen move, and the measured round trip.
  assert.equal(await page.locator("#mobile-debug-toggle").getAttribute("aria-expanded"), "true");
  assert.equal(await page.locator("#dbg-scores .score").count(), 7);
  assert.equal(await page.locator("#dbg-scores .score.best").count(), 1);
  assert.match(await page.locator("#dbg-chose").innerText(), /Column [1-7]/);
  assert.match(await page.locator("#dbg-round-trip").innerText(), /^\d+\.\d ms$/);
});

test("desktop players can scroll to the timing rows on a short screen", async () => {
  // Given a desktop viewport too short for the sidebar with Debug open.
  await page.setViewportSize({ width: 1366, height: 600 });
  await openGame();
  await page.locator("#debug-mode").check();

  // When the player scrolls down to see Debug.
  await page.mouse.wheel(0, 700);

  // Then the round-trip row is inside the viewport.
  await page.waitForFunction(() => {
    const row = document.querySelector("#dbg-round-trip")?.getBoundingClientRect();
    return row && row.top >= 0 && row.bottom <= innerHeight && window.scrollY > 0;
  });
});

test("Debug shows long score bounds without truncating them on a phone", async () => {
  // Given AI Debug open at phone width and depth three.
  await page.setViewportSize({ width: 390, height: 844 });
  await openGame();
  await page.locator("#game-settings-toggle").click();
  await page.locator("#depth").selectOption("3");
  await page.locator("#game-settings-toggle").click();
  await page.locator("#mobile-debug-toggle").click();
  await page.locator("#new-game").click();

  // When the player reaches a position with a forced loss in one of the searched branches.
  for (const key of "317544") {
    await waitForStatus("Your turn");
    await page.keyboard.press(key);
  }
  await waitForStatus("Your turn");

  // Then the terminal-score bound and the other column scores fit their cells in Debug and the strip.
  const scores = page.locator("#dbg-scores .score, .ai-score");
  assert((await scores.allInnerTexts()).includes("≤-50k"));
  assert(await scores.evaluateAll(fields => fields.every(field => field.scrollWidth <= field.clientWidth)));
});

test("the winning computer token drops after the player's token and before the win is shown", async () => {
  // Given an untimed game one turn away from a computer win.
  await page.setViewportSize({ width: 1366, height: 768 });
  await page.emulateMedia({ reducedMotion: "reduce" });
  try {
    await openGame();
    await page.locator("#depth").selectOption("1");
    await page.locator("#search-time-limit").uncheck();
    await page.locator("#new-game").click();
    for (const key of "4255") {
      await waitForStatus("Your turn");
      await page.keyboard.press(key);
    }
    await waitForStatus("Your turn");
    await page.emulateMedia({ reducedMotion: "no-preference" });
    const events = await page.evaluateHandle(() => {
      const events: string[] = [];
      const labels: (string | null | undefined)[] = [];
      for (const type of ["animationstart", "animationend"]) {
        document.querySelector("#board")?.addEventListener(type, event => {
          if (!(event instanceof AnimationEvent) || event.animationName !== "warm-drop" ||
              !(event.target instanceof HTMLElement)) return;
          const role = event.target.classList.contains("ai") ? "AI" : "player";
          events.push(`${role} ${event.type}`);
          if (role === "AI" && type === "animationstart") {
            labels.push(document.querySelector("#new-game")?.textContent);
          }
        });
      }
      return { events, labels };
    });

    // When the player makes the last move and the computer replies.
    await page.keyboard.press("7");
    await waitForStatus("AI wins");

    // Then both tokens have landed in order and the winning line is visible.
    assert.deepEqual(await events.jsonValue(), {
      events: ["player animationstart", "player animationend", "AI animationstart", "AI animationend"],
      labels: ["Resign"],
    });
    assert.equal(await page.locator(".cell.winning").count(), 4);
    assert.equal(await page.locator("#new-game").innerText(), "New Game");
    assert.equal(await page.locator("#new-game").isEnabled(), true);
    assert.equal(await page.locator("#dbg-reason").textContent(), "Instant win");
  } finally {
    await page.emulateMedia({ reducedMotion: "reduce" });
  }
});

test("a forced desktop viewport on a phone fills the screen without moving the controls", async () => {
  // Given a narrow touch screen whose browser lays the page out at desktop width.
  const phone = await browser.newPage({
    viewport: { width: 393, height: 850 },
    isMobile: true,
    hasTouch: true,
  });
  try {
    await phone.route(baseURL, async route => {
      const response = await route.fetch();
      const body = (await response.text()).replace("width=device-width, initial-scale=1.0", "width=980");
      await route.fulfill({ response, body });
    });

    // When the desktop layout opens.
    await phone.goto(baseURL);
    await phone.locator(".cell").last().waitFor();

    // Then the board occupies most of the visible width, below the game controls.
    const { widthRatio, boardTop, controlsBottom, desktopWidth } = await phone.evaluate(() => {
      const board = document.querySelector("#board")!.getBoundingClientRect();
      const controls = document.querySelector(".controls")!.getBoundingClientRect();
      return {
        widthRatio: board.width / innerWidth,
        boardTop: board.top,
        controlsBottom: controls.bottom,
        desktopWidth: innerWidth,
      };
    });
    assert.equal(desktopWidth, 980);
    assert(widthRatio >= 0.85, `Board fills only ${Math.round(widthRatio * 100)}% of the screen`);
    assert(boardTop >= controlsBottom);
  } finally {
    await phone.close();
  }
});

test("phone settings explain search depth and apply both choices to the next game", async () => {
  // Given a phone-width game with settings collapsed.
  await page.setViewportSize({ width: 390, height: 844 });
  await openGame();
  assert.equal(await page.locator("#depth-help").isVisible(), false);

  // When the player opens settings, selects AI first and depth two, and turns the limit off.
  await page.locator("#game-settings-toggle").click();
  const depth = page.locator("#depth");
  assert.equal(await page.locator("#depth-help").isVisible(), true);
  assert.equal(await depth.getAttribute("aria-describedby"), "depth-help");
  assert.equal(await depth.inputValue(), "1");
  assert.equal(await depth.locator("option").last().getAttribute("value"), "11");
  const toggle = await page.locator("label.toggle-switch").boundingBox();
  const select = await depth.boundingBox();
  assert(toggle && select && toggle.x + toggle.width < select.x && Math.abs(toggle.y - select.y) < 20);
  await page.locator("label.toggle-switch").click();
  await depth.selectOption("2");
  const limit = page.getByRole("switch", { name: "Time limit" });
  assert.equal(await limit.isChecked(), true);
  assert.equal(await page.locator("#search-time-limit-help").innerText(), "3 s per AI move");
  await limit.uncheck();
  assert.equal(await page.locator("#search-time-limit-help").innerText(), "Searches to the selected depth");

  await page.locator("#mobile-debug-toggle").click();
  await page.locator("#new-game").click();

  // Then the AI opens the game and Debug reports the selected depth cap.
  await waitForStatus("Your turn");
  assert.equal(await page.locator(".cell.ai").count(), 1);
  assert.equal(await page.locator(".cell.player").count(), 0);
  assert.equal(await page.locator("#dbg-depth").innerText(), "2 of 2");
});
