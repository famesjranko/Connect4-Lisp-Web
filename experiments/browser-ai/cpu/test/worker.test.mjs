import assert from "node:assert/strict";
import test from "node:test";

test("the worker echoes request IDs and responds to invalid and valid requests", async t => {
  // Given the worker module with a captured message handler.
  let handleMessage;
  const replies = [];
  globalThis.self = {
    addEventListener(event, handler) {
      assert.equal(event, "message");
      handleMessage = handler;
    },
    postMessage(reply) {
      replies.push(reply);
    },
  };
  t.after(() => { delete globalThis.self; });
  await import("../dist/worker.js");

  // When the worker receives an invalid request followed by a valid one.
  handleMessage({ data: { id: 1, moves: [7], depth: 2 } });
  handleMessage({ data: { id: 2, moves: [], depth: 2 } });

  // Then it sends an error followed by the expected search result.
  assert.deepEqual(replies, [
    { id: 1, error: "Move 1 must be an integer column from 0 to 6" },
    { id: 2, column: 3, score: 0, evaluations: 13 },
  ]);
});
