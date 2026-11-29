import { searchWithinBudget } from "./engine.js";
import { readIdentity, readRequest, type SearchReply } from "./search-protocol.js";

const worker = self as DedicatedWorkerGlobalScope;

worker.addEventListener("message", ({ data }: MessageEvent<unknown>) => {
  let reply: SearchReply;
  try {
    const { requestId, revision, moves, maxDepth, budgetMs } = readRequest(data);
    reply = { kind: "result", requestId, revision, result: searchWithinBudget(moves, maxDepth, budgetMs) };
  } catch (error) {
    const message = error instanceof Error ? error.message : "Computer search failed";
    reply = { kind: "error", identity: readIdentity(data), message };
  }
  worker.postMessage(reply);
});
