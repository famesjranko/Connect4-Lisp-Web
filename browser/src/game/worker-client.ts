import type { TimedResult } from "./engine.js";
import { CAPACITY } from "./rules.js";
import { readReply, type SearchRequest } from "./search-protocol.js";

export interface SearchClient {
  findMove(request: SearchRequest): Promise<TimedResult>;
  cancel(): void;
}

const WORKER_OVERHEAD_MS = 2_000;

export class WorkerSearchClient implements SearchClient {
  private worker: Worker | undefined;
  private failPending: ((error: Error) => void) | undefined;

  constructor(private readonly createWorker = () => new Worker(new URL("./worker.js", import.meta.url), { type: "module" })) {}

  async findMove(request: SearchRequest): Promise<TimedResult> {
    if (this.failPending) throw new Error("A search is already in progress");
    const worker = this.worker ??= this.createWorker();

    return new Promise((resolve, reject) => {
      const clear = () => {
        if (timeout !== undefined) window.clearTimeout(timeout);
        worker.onmessage = null;
        worker.onerror = null;
        worker.onmessageerror = null;
        this.failPending = undefined;
      };
      const fail = (error: Error) => {
        clear();
        this.terminate();
        reject(error);
      };
      const timeout = request.budgetMs === null ? undefined : window.setTimeout(
        () => fail(new Error("Computer search did not respond")),
        request.budgetMs + WORKER_OVERHEAD_MS,
      );
      this.failPending = fail;

      worker.onmessage = ({ data }: MessageEvent<unknown>) => {
        if (this.worker !== worker) return;
        try {
          const reply = readReply(data);
          const identity = reply.kind === "result" ? reply : reply.identity;
          if (identity && (identity.requestId !== request.requestId || identity.revision !== request.revision)) return;
          if (reply.kind === "error") throw new Error(reply.message);
          const depth = reply.result.completedDepth;
          const depthCap = Math.min(request.maxDepth, CAPACITY - request.moves.length);
          if (depth !== null && depth > depthCap) throw new Error("Computer exceeded the depth cap");
          if (request.budgetMs === null && reply.result.reason !== "immediate-win" &&
              reply.result.reason !== "immediate-block" &&
              (reply.result.reason !== "depth-limit" || depth !== depthCap)) {
            throw new Error("Computer search stopped before the selected depth");
          }

          clear();
          resolve(reply.result);
        } catch (error) {
          fail(error instanceof Error ? error : new Error("Computer search failed"));
        }
      };
      worker.onerror = event => {
        event.preventDefault();
        fail(new Error(event.message || "Computer search worker failed"));
      };
      worker.onmessageerror = () => fail(new Error("Computer search reply could not be read"));
      try {
        worker.postMessage(request);
      } catch (error) {
        fail(error instanceof Error ? error : new Error("Computer search could not start"));
      }
    });
  }

  cancel(): void {
    if (this.failPending) this.failPending(new Error("Computer search cancelled"));
    else this.terminate();
  }

  private terminate(): void {
    this.worker?.terminate();
    this.worker = undefined;
  }
}
