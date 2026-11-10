# Autoresearch Dashboard: parseff generic combinator performance before 0.6.0

**Batches:** 4 | **Runs:** 17 | **Kept:** 9 | **Runner-ups:** 7 | **Discarded:** 1 | **Failed:** 0
**Baseline:** ir_geomean: 835603.4 instructions (#1)
**Best:** ir_geomean: 702114.4 instructions (#17, -15.98%)
**Confidence:** 3.6x (best gain / MAD of all runs; the metric is deterministic, so MAD here is the spread between candidates, not noise)
**Stop:** 16/30 experiments | 0/3 plateau batches | 77/120 minutes

| # | batch | hypothesis | candidate ref | ir_geomean | vs baseline | cycles ratio | status |
|---|-------|------------|---------------|------------|-------------|--------------|--------|
| 1 | 0 | baseline | baseline | 835603.4 | +0.00% |  | keep |
| 2 | 1 | one-of-optional-direct | 08511b19cfbb | 792761.0 | -5.13% | 0.9348 | keep |
| 3 | 1 | repeat-frame-reuse | 0a4d48e0ee5d | 815257.5 | -2.43% |  | runner_up |
| 4 | 1 | cheaper-get-state | 907b49ffd0ba | 814404.9 | -2.54% |  | runner_up |
| 5 | 1 | combine-one-of-and-repeat-frame | 0a4d48e0ee5d | 772485.0 | -7.55% | 0.9945 | keep |
| 6 | 2 | state-cache-fast-path | 243561d4df8f | 757391.2 | -9.36% | 0.9944 | keep |
| 7 | 2 | cheap-failure-record | f3f4b82099fd | 771102.3 | -7.72% |  | runner_up |
| 8 | 2 | per-parse-setup | 6e5cdf39f938 | 762181.3 | -8.79% |  | runner_up |
| 9 | 2 | combine-cache-and-failure-record | f3f4b82099fd | 755965.8 | -9.53% | 0.9911 | keep |
| 10 | 3 | primitive-entry-overhead | 3e4b4984e209 | 724341.3 | -13.32% | 0.9636 | keep |
| 11 | 3 | per-parse-setup-merge | 30170ce4bee9 | 748639.2 | -10.41% |  | runner_up |
| 12 | 3 | remaining-closure-paths | a55ee1ddc54a | 755790.8 | -9.55% |  | runner_up |
| 13 | 3 | combine-primitives-and-setup | 30170ce4bee9 | 717315.9 | -14.16% | 0.986 | keep |
| 14 | 4 | list-build-in-order | ce42c99cd3c8 | 702081.8 | -15.98% | 1.0417 | discard |
| 15 | 4 | binary-utf8-fast-path | 36f5aea18a05 | 712825.3 | -14.69% | 1.0006 | runner_up |
| 16 | 4 | streaming-refill-cost | e4328e9f9446 | 707003.3 | -15.39% | 0.9874 | keep |
| 17 | 4 | combine-streaming-and-binary-utf8 | 36f5aea18a05 | 702114.4 | -15.98% | 0.999 | keep |
