import { cp, mkdir, readFile, writeFile } from "node:fs/promises";

const themeSource = new URL("../../static/", import.meta.url);
const output = new URL("../../dist/browser/", import.meta.url);
const themes = ["modern", "arcade", "terminal", "neon", "paper", "midnight", "sunset", "hacker"];

// Debug label and value pairs are grouped so wide layouts can show them as tiles.
const debugTiming = `<div class="debug-stats">
            <div class="debug-row"><span>Search time:</span><span id="dbg-time">—</span></div>
            <div class="debug-row"><span>Round trip:</span><span id="dbg-round-trip">—</span></div>
            <div class="debug-row"><span>Completion:</span><span id="dbg-reason">—</span></div>
            </div>`;

const mobileControls = `<button type="button" class="btn mobile-only" id="restart-game" hidden>New Game</button>
            $1
            <button type="button" class="mobile-only disclosure" id="game-settings-toggle" aria-expanded="false" aria-controls="settings-row">Game settings</button>
            <button type="button" class="mobile-only disclosure" id="mobile-debug-toggle" aria-expanded="false" aria-controls="debug-panel">AI Debug</button>`;

function replaceOne(html: string, pattern: RegExp, replacement: string): string {
  const matches = [...html.matchAll(pattern)];
  if (matches.length !== 1) throw new Error(`Expected one match for ${pattern}, got ${matches.length}`);
  return html.replace(pattern, replacement);
}

function adaptTheme(source: string, theme: string): string {
  // These hooks are shared by the existing server pages. Keep their layout and CSS.
  let html = replaceOne(source, /<html lang="en">/g, `<html lang="en" data-theme="${theme}">`);
  html = replaceOne(html, /<script src="game-client\.js"><\/script>/g, '<script type="module" src="./ui/game-page.js"></script>');
  html = replaceOne(html, /<link href="https:\/\/fonts\.googleapis\.com\/[^"]+" rel="stylesheet">/g, '<link href="./fonts/themes.css" rel="stylesheet">');
  html = replaceOne(html, /<div class="slot-indicator">\s*<span[^>]+>[^<]+<\/span>\s*<button[^>]+>[^<]+<\/button>\s*<\/div>/g, "");
  html = replaceOne(html, /<span class="status" id="status">/g, '<span class="status" id="status" role="status">');
  html = replaceOne(html, /<span class="stats" id="stats"><\/span>/g,
    '<span class="stats" id="stats"></span>\n            <button type="button" class="btn" id="retry-search" hidden>Retry</button>');
  html = replaceOne(html, /<span>Depth:<\/span>(<span id="dbg-depth">)/g, '<span>Completed depth:</span>$1');
  html = replaceOne(html, /(<div class="debug-row"><span>Completed depth:[\s\S]*?<span id="dbg-block">[^<]*<\/span><\/div>)/g,
    '<div class="debug-stats">\n            $1\n            </div>');
  html = replaceOne(html, /(<div class="debug-chose">[^\n]+<\/div>)/g,
    `<p id="dbg-bound-note" hidden>≤ means the score may be lower.</p>\n            $1\n            ${debugTiming}`);
  html = replaceOne(html, /(<button class="btn" id="new-game">[^<]+<\/button>)/g, mobileControls);
  html = replaceOne(html, /<select id="theme-dropdown"/g, '<select id="theme-dropdown" aria-label="Theme"');
  const themeMenu = html.match(/<div class="theme-select">[\s\S]*?<\/select>\s*<\/div>/)?.[0];
  if (!themeMenu) throw new Error(`Missing theme menu in ${theme}`);
  html = html.replace(themeMenu, "").replace("</header>", `    ${themeMenu}\n        </header>`);
  html = replaceOne(html, /<option value="4" selected>4<\/option>/g, '<option value="4">4</option>');
  html = replaceOne(html, /<option value="8">8<\/option>/g,
    '<option value="8">8</option>\n                        <option value="9">9</option>\n                        <option value="10" selected>10</option>\n                        <option value="11">11</option>');
  html = replaceOne(html, /<input type="checkbox" id="ai-first-toggle">/g,
    '<input type="checkbox" id="ai-first-toggle" aria-label="Computer moves first">');
  html = replaceOne(html, /(<span(?: class="setting-label")?>:?first[:=]?<\/span>)(?=\s*<div class="toggle)/gi,
    '$1\n                    <label class="mobile-only" for="ai-first-toggle">First move</label>');
  html = replaceOne(html, /<select id="depth"/g,
    '<label class="mobile-only" for="depth">Search depth</label>\n                    <select id="depth" aria-label="Maximum search depth" aria-describedby="depth-help"');
  html = replaceOne(html, /(<label class="debug-check"><input type="checkbox" id="debug-mode")/g,
    `<p class="mobile-only" id="depth-help">How many moves ahead the AI can look.</p>
            <label class="search-time-limit"><input type="checkbox" role="switch" id="search-time-limit" checked aria-describedby="search-time-limit-help">
              <span>Time limit</span><small id="search-time-limit-help"></small></label>
            $1`);
  html = html.replaceAll("<footer><footer>", "<footer>");
  html = html.replace("<title>Connect 4 · Lisp AI</title>", "<title>Connect 4</title>");
  html = html.replace(/<p class="tagline">[^<]*lisp ai[^<]*<\/p>/ig, '<p class="tagline">Runs in your browser</p>');
  html = html.replace("sbcl — connect4-ai", "connect4-ai — browser").replace('CL-USER&gt; (load "connect4")', '&gt; connect4');
  if (theme === "paper") {
    html = replaceOne(html, /animation: drop 0\.4s ease-in;/g, "animation: pencil-drop 0.4s ease-in;");
  }
  if (theme === "midnight") {
    html = replaceOne(html, /animation: star-drop 0\.4s ease-in ease-out;/g, "animation: star-drop 0.4s ease-in-out;");
  }
  if (theme === "hacker") {
    html = html.replace(/(class="col-num" data-col=")(\d)(">)[0-6]/g, (_, start: string, column: string, end: string) =>
      start + column + end + (Number(column) + 1)
    );
    html = html.replace("keys: 0-6 drop", "keys: 1-7 drop");
  }

  return html.replace("</head>", '    <link href="./game.css" rel="stylesheet">\n</head>');
}

await mkdir(output, { recursive: true });
await cp(new URL("index.html", themeSource), new URL("index.html", output));
await cp(new URL("../assets/game.css", import.meta.url), new URL("game.css", output));
await cp(new URL("../assets/fonts/", import.meta.url), new URL("fonts/", output), { recursive: true });
for (const theme of themes) {
  const source = await readFile(new URL(`${theme}.html`, themeSource), "utf8");
  await writeFile(new URL(`${theme}.html`, output), adaptTheme(source, theme));
}
