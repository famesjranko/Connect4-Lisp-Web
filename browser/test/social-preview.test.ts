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

/** Width and height from a JPEG's start-of-frame segment. */
function jpegSize(jpeg: Buffer): { width: number; height: number } {
  assert.equal(jpeg.readUInt16BE(0), 0xffd8, "not a JPEG");
  let at = 2;
  while (at + 9 <= jpeg.length) {
    assert.equal(jpeg[at], 0xff, "bad JPEG segment");
    const marker = jpeg[at + 1] ?? 0;
    // SOF0 to SOF15, except DHT (C4), JPG (C8) and DAC (CC), carry the size.
    if (marker >= 0xc0 && marker <= 0xcf && ![0xc4, 0xc8, 0xcc].includes(marker)) {
      return { height: jpeg.readUInt16BE(at + 5), width: jpeg.readUInt16BE(at + 7) };
    }
    at += 2 + jpeg.readUInt16BE(at + 2);
  }
  assert.fail("JPEG has no start-of-frame segment");
}

test("the link preview image ships with the deploy at the size the page declares", async () => {
  // Given the built page.
  const html = await readFile(new URL("index.html", deploy), "utf8");

  // When the og:image URL is resolved to a file in the deploy folder.
  const image = new URL(meta(html, "og:image"));
  const jpeg = await readFile(new URL(`.${image.pathname}`, deploy));

  // Then the URL is absolute HTTPS on the page's own site.
  assert.equal(image.protocol, "https:");
  assert.equal(image.origin, new URL(meta(html, "og:url")).origin);
  // And the file is the declared type at the declared width and height.
  assert.equal(meta(html, "og:image:type"), "image/jpeg");
  assert.deepEqual(jpegSize(jpeg), {
    width: Number(meta(html, "og:image:width")),
    height: Number(meta(html, "og:image:height")),
  });
});
