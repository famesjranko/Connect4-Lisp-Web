import test from 'node:test';
import assert from 'node:assert/strict';
import {budgetProfile} from './budget-profile.mjs';

test('Given variable timings, when budgets are compared, then median and all-sample limits stay distinct', () => {
  // Given depths are unordered and their costs need not increase monotonically.
  const engines = {CPU: {rows: [
    {fixture: 'empty', depth: 8, samples: [{roundTripMs: 99}, {roundTripMs: 101}]},
    {fixture: 'empty', depth: 6, samples: [{roundTripMs: 120}, {roundTripMs: 120}]},
    {fixture: 'empty', depth: 4, samples: [{roundTripMs: 20}, {roundTripMs: 40}]},
  ]}};

  // When the profile uses a 100 ms threshold.
  const result = budgetProfile(engines, [100]);

  // Then the deepest median-qualified search differs from the consistently qualified one.
  assert.deepEqual(result.rows, [{engine: 'CPU', fixture: 'empty', budgetMs: 100,
    medianDepth: 8, allSamplesDepth: 4, testedDepths: [4, 6, 8]}]);
});

test('Given no search fits, when a profile is made, then it does not invent a passing depth', () => {
  // Given every measured search takes longer than the threshold.
  const engines = {GPU: {rows: [{fixture: 'empty', depth: 1, samples: [{roundTripMs: 101}]}]}};

  // When the profile uses a 100 ms threshold.
  const result = budgetProfile(engines, [100]);

  // Then neither the median nor the full sample set qualifies.
  assert.equal(result.rows[0].medianDepth, null);
  assert.equal(result.rows[0].allSamplesDepth, null);
});
