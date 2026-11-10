# Autoresearch Dashboard: parseff generic combinator performance before 0.6.0

**Batches:** 1 | **Runs:** 5 | **Kept:** 3 | **Runner-ups:** 2 | **Discarded:** 0 | **Failed:** 0
**Baseline:** ir_geomean: 835603.4 instructions (#1)
**Best:** ir_geomean: 772485.0 instructions (#5, -7.55%)
**Confidence:** 3.0x (best gain / MAD of all runs; the metric is deterministic, so MAD here is the spread between candidates, not noise)
**Stop:** 4/30 experiments | 0/3 plateau batches | 13/120 minutes

| # | batch | hypothesis | candidate ref | ir_geomean | vs baseline | cycles ratio | status |
|---|-------|------------|---------------|------------|-------------|--------------|--------|
| 1 | 0 | baseline | baseline | 835603.4 | +0.00% |  | keep |
| 2 | 1 | one-of-optional-direct | 08511b19cfbb | 792761.0 | -5.13% | 0.8774 | keep |
| 3 | 1 | repeat-frame-reuse | 0a4d48e0ee5d | 815257.5 | -2.43% |  | runner_up |
| 4 | 1 | cheaper-get-state | 907b49ffd0ba | 814404.9 | -2.54% |  | runner_up |
| 5 | 1 | combine-one-of-and-repeat-frame | 0a4d48e0ee5d | 772485.0 | -7.55% | 0.9945 | keep |
