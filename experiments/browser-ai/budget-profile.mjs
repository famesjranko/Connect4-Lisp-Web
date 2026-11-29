// Fixed-depth measurements describe observed latency, not a cancellable deadline.
export function budgetProfile(engines, budgetsMs = [100, 250, 1000]) {
  if (budgetsMs.some(ms => !Number.isFinite(ms) || ms <= 0)) {
    throw new Error('Latency budgets must be positive finite milliseconds');
  }
  const rows = [];
  for (const [engine, report] of Object.entries(engines)) {
    if (report.error) throw new Error(`Cannot profile failed engine: ${engine}`);
    for (const fixture of new Set(report.rows.map(row => row.fixture))) {
      const measurements = report.rows.filter(row => row.fixture === fixture);
      for (const row of measurements) {
        if (!Number.isInteger(row.depth) || row.depth < 1 || !row.samples.length ||
            row.samples.some(s => !Number.isFinite(s.roundTripMs) || s.roundTripMs < 0)) {
          throw new Error(`Invalid timing data: ${engine}/${fixture}`);
        }
      }
      for (const budgetMs of budgetsMs) {
        let medianDepth = null;
        let allSamplesDepth = null;
        for (const row of measurements) {
          const times = row.samples.map(s => s.roundTripMs).sort((a, b) => a - b);
          const middle = Math.floor(times.length / 2);
          const median = times.length % 2 ? times[middle] : (times[middle - 1] + times[middle]) / 2;
          if (median <= budgetMs) medianDepth = Math.max(medianDepth ?? 0, row.depth);
          if (times.at(-1) <= budgetMs) allSamplesDepth = Math.max(allSamplesDepth ?? 0, row.depth);
        }
        rows.push({engine, fixture, budgetMs, medianDepth, allSamplesDepth,
          testedDepths: measurements.map(row => row.depth).sort((a, b) => a - b)});
      }
    }
  }
  return {method: 'Largest tested fixed depth within observed latency; initialization excluded; not a deadline guarantee', rows};
}
