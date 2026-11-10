# Autoresearch Dashboard: parseff generic combinator performance before 0.6.0

**Batches:** 2 | **Runs:** 9 | **Kept:** 5 | **Runner-ups:** 4 | **Discarded:** 0 | **Failed:** 0
**Baseline:** ir_geomean: 835603.4 instructions (#1)
**Best:** ir_geomean: 755965.8 instructions (#9, -9.53%)
**Confidence:** 4.8x (best gain / MAD of all runs; the metric is deterministic, so MAD here is the spread between candidates, not noise)
**Stop:** 8/30 experiments | 0/3 plateau batches | 26/120 minutes

| # | batch | hypothesis | candidate ref | ir_geomean | vs baseline | cycles ratio | status |
|---|-------|------------|---------------|------------|-------------|--------------|--------|
| 1 | 0 | baseline | baseline | 835603.4 | +0.00% |  | keep |
| 2 | 1 | one-of-optional-direct | 08511b19cfbb | 792761.0 | -5.13% | 0.8774 | keep |
| 3 | 1 | repeat-frame-reuse | 0a4d48e0ee5d | 815257.5 | -2.43% |  | runner_up |
| 4 | 1 | cheaper-get-state | 907b49ffd0ba | 814404.9 | -2.54% |  | runner_up |
| 5 | 1 | combine-one-of-and-repeat-frame | 0a4d48e0ee5d | 772485.0 | -7.55% | 0.9945 | keep |
| 6 | 2 | state-cache-fast-path | 243561d4df8f | 757391.2 | -9.36% | 0.9297 | keep |
| 7 | 2 | cheap-failure-record | f3f4b82099fd | 771102.3 | -7.72% |  | runner_up |
| 8 | 2 | per-parse-setup | 6e5cdf39f938 | 762181.3 | -8.79% |  | runner_up |
| 9 | 2 | combine-cache-and-failure-record | f3f4b82099fd | 755965.8 | -9.53% | 0.9911 | keep |
