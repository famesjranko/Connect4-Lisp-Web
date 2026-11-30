import { cp, rm } from "node:fs/promises";

const assets = new URL("../assets/", import.meta.url);
const output = new URL("../../dist/browser/", import.meta.url);

// Start clean so pages removed from assets/ cannot linger in a deploy.
// The TypeScript builds run after this and write into the same folder.
await rm(output, { recursive: true, force: true });
await cp(assets, output, { recursive: true });
