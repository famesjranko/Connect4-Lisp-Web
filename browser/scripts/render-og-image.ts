// Renders og/og-image.html to assets/og-image.png at the 1200x630 size that
// link previews expect.
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const source = new URL("../og/og-image.html", import.meta.url);
const output = fileURLToPath(new URL("../assets/og-image.png", import.meta.url));

const browser = await chromium.launch();
try {
  const page = await browser.newPage({ viewport: { width: 1200, height: 630 } });
  await page.goto(source.href);
  await page.evaluate(() => document.fonts.ready);
  await page.screenshot({ path: output });
} finally {
  await browser.close();
}
