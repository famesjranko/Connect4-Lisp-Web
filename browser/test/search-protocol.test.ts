import assert from "node:assert/strict";
import { test } from "node:test";
import { readRequest } from "../src/game/search-protocol.js";

test("the worker accepts depth 11 as the maximum", () => {
  // Given a valid request template and two depths at the upper boundary.
  const request = { requestId: 1, revision: 1, moves: [], budgetMs: null };

  // When each request is sent to the protocol parser.
  const accepted = readRequest({ ...request, maxDepth: 11 });
  const beyondCap = () => readRequest({ ...request, maxDepth: 12 });

  // Then depth 11 is accepted and depth 12 is rejected.
  assert.equal(accepted.maxDepth, 11);
  assert.throws(beyondCap, /Invalid depth cap/);
});
