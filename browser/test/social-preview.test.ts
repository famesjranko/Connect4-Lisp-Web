import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { test } from "node:test";

// Compiled into .test-build/test/, so the deploy folder is three levels up.
const deploy = new URL("../../../dist/browser/", import.meta.url);

function meta(html: string, property: string): string {
  const content = html.match(new RegExp(`<meta property="${property}" content="([^"]*)">`))?.[1];
  assert.ok(content, `index.html has no ${property}`);
  return content;
}

test("the link preview image ships with the deploy at the size the page declares", async () => {
  // Given the built page.
  const html = await readFile(new URL("index.html", deploy), "utf8");

  // When the og:image URL is resolved to a file in the deploy folder.
  const image = new URL(meta(html, "og:image"));
  const png = await readFile(new URL(`.${image.pathname}`, deploy));

  // Then the URL is absolute HTTPS on the page's own site.
  assert.equal(image.protocol, "https:");
  assert.equal(image.origin, new URL(meta(html, "og:url")).origin);
  // And the file is a PNG whose header matches the declared width and height.
  assert.deepEqual([...png.subarray(1, 4)], [...Buffer.from("PNG")]);
  assert.equal(png.readUInt32BE(16), Number(meta(html, "og:image:width")));
  assert.equal(png.readUInt32BE(20), Number(meta(html, "og:image:height")));
});
