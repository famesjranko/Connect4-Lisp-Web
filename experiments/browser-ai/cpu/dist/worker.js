import { search } from "./engine.js";
const worker = self;
worker.addEventListener("message", ({ data }) => {
    const id = data?.id;
    try {
        if (data == null)
            throw new TypeError("Expected a search request");
        worker.postMessage({ id, ...search(data.moves, data.depth) });
    }
    catch (error) {
        worker.postMessage({ id, error: error instanceof Error ? error.message : String(error) });
    }
});
