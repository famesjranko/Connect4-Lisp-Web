import { search } from "./engine.js";

interface SearchRequest {
  id?: unknown;
  moves: number[];
  depth: number;
}

const worker = self as DedicatedWorkerGlobalScope;

worker.addEventListener("message", ({ data }: MessageEvent<SearchRequest | null>) => {
  const id = data?.id;
  try {
    if (data == null) throw new TypeError("Expected a search request");
    worker.postMessage({ id, ...search(data.moves, data.depth) });
  } catch (error) {
    worker.postMessage({ id, error: error instanceof Error ? error.message : String(error) });
  }
});
