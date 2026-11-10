# Worklog: parseff generic combinator overhead

- Session start: 2026-11-10
- Branch: autoresearch/perf-0.6.0-2026-11-10, base b720135 (0.5.0 plus
  `capture`, `recover`, `warn ?pos`)
- Host: 512 cores, shared and loaded (load average about 110-130 during
  setup). OCaml 5.3.0 without flambda. Hardware counters work
  (`perf stat -e cycles:u`, `perf_event_paranoid=0`). Primary metric is the
  callgrind instruction count; the paired cycles comparison is the gate.

## Data summary
`bench/autoresearch/ar_bench.ml`, 35 cases. Small cases run 2000 iterations
under callgrind, large and streaming cases 3.

Kept from October (22, same names): `json_generic_small`,
`json_optimized_small`, `csv_generic_small`, `csv_fused_small`,
`arith_small`, `tlv_10x`, `utf8_mixed`, `json_generic_large` (20k numbers,
`sep_by`), `csv_lines_large` (20k lines, `many` of `sep_by`),
`arith_large` (20k terms, `fold_left` + `or_`), `stream_csv_lines_4k`,
`stream_regex_words_4k`, `stream_be_int32_4k`, `stream_json_64k`,
`kw_backtrack_small` (`one_of` of 6 `consume`, last matches),
`kw_backtrack_label` (`one_of` of 6 labelled `satisfy`), `json_value_backtrack`,
`json_ctx_backtrack` (recursive JSON with `rec_`, `expect`, `context`),
`err_json_unclosed_1k`, `err_keyword_miss`, `err_stream_unclosed_4k`,
`stream_backtrack_64k`.

New, in the primary metric (9):
- `many_digits_small` / `many_digits_large`: `many` of (digits, skip
  whitespace), 10 / 20k numbers, checksum of the values.
- `one_of_char_small` / `one_of_char_large`: `many` of `one_of` with 6 `char`
  alternatives, input cycles a..f (average 2.5 failed alternatives per
  element), 12 / 60k chars, checksum of the alternative indices.
- `or_pair_large`: `many` of `or_ (char 'x') (char 'y')`, 60k chars, half
  take the right branch.
- `optional_small` / `optional_large`: `many` of (`optional (char '-')`,
  digits, skip whitespace), 10 / 20k signed numbers, checksum.
- `end_by_large`: `end_by` (letters) (`char ';'`), 20k words, total length.

Reference hand loops, not in the primary metric (4): `ref_json_loop_small`,
`ref_json_loop_large` (same grammar and element functions as
`json_generic_*`, loop with `peek_char`), `ref_csv_loop_small` (as
`csv_generic_small`), `ref_csv_loop_large` (as `csv_lines_large`).

## Baseline
### Run 1, batch 0: baseline - ir_geomean=835603.4 (KEEP)
- Timestamp: 2026-11-10
- Base: b720135 (harness uncommitted at the time of the run)
- Determinism: two runs of `./autoresearch.sh` gave byte-identical output.
- Gaps: gap_json_small=1.0408, gap_json_large=1.0882, gap_csv_small=1.0831,
  gap_csv_large=1.0830.
- A/A cycles (`autoresearch.cycles.sh`, same build twice, 5 rounds, core 7):
  round ratios 0.9865, 1.0145, 0.9813, 1.0073, 0.9896; median 0.9896.
  Per-case ratios range from 0.58 to 1.95 in single rounds; per-case medians
  from 0.92 to 1.10.
- Checks: `./autoresearch.checks.sh` exit 0, 14 test suites passed.

| case | ir/iter | minor words/iter |
|---|---:|---:|
| json_generic_small | 15102.1 | 140 |
| json_optimized_small | 13255.4 | 183 |
| csv_generic_small | 9846.1 | 138 |
| csv_fused_small | 9358.2 | 181 |
| arith_small | 8625.0 | 86 |
| tlv_10x | 6927.6 | 51 |
| utf8_mixed | 4220.6 | 31 |
| json_generic_large | 23374855.0 | 200054 |
| csv_lines_large | 68300165.3 | 1739956 |
| arith_large | 19084043.3 | 155934 |
| stream_csv_lines_4k | 77825687.7 | 1740560 |
| stream_regex_words_4k | 179854237.3 | 8100414 |
| stream_be_int32_4k | 12020116.0 | 500718 |
| stream_json_64k | 24172196.7 | 200658 |
| kw_backtrack_small | 178665.1 | 7464 |
| kw_backtrack_label | 662602.0 | 8070 |
| json_value_backtrack | 935315.4 | 26728 |
| json_ctx_backtrack | 1911984.3 | 84525 |
| err_json_unclosed_1k | 249926.9 | 2495 |
| err_keyword_miss | 463393.0 | 19108 |
| err_stream_unclosed_4k | 1950686.0 | 16025 |
| stream_backtrack_64k | 23490896.3 | 1168835 |
| many_digits_small | 11135.1 | 134 |
| many_digits_large | 12245590.0 | 160054 |
| one_of_char_small | 17100.3 | 394 |
| one_of_char_large | 51370433.3 | 1360122 |
| or_pair_large | 26891567.3 | 360058 |
| optional_small | 13260.6 | 186 |
| optional_large | 13510950.0 | 260056 |
| end_by_large | 12230750.7 | 154347 |
| ref_json_loop_small | 14509.4 | 135 |
| ref_json_loop_large | 21479523.0 | 240029 |
| ref_csv_loop_small | 9090.4 | 129 |
| ref_csv_loop_large | 63067733.3 | 2179923 |

## Key Insights
- In instructions, the combinator versions are only 4-9% above the hand
  loops. The 1.4x reported this week does not show in instruction counts
  here. The reference loops here use the same element parsers
  (`take_while`, which allocates a string) as the combinator versions; the
  hand loop from this week used `take_while_span`. In cycles (30 iterations,
  3 runs, core 7, process start included) the gap is about 1.01 for JSON
  and about 1.18 for CSV (csv_lines_large 772-804M vs ref 659-681M cycles),
  so the CSV gap is about twice as large in cycles as in instructions.
  Element work dominates:
  `float_of_string`, string slices and GC are 35-73% of the large cases.
- Shared per-call costs: `get_state ()` about 13 instructions per call; frame
  push about 12-14, pop about 5; a failure that ends a loop about 75.
- `one_of` is the most expensive combinator per element (856 instructions
  per char in `one_of_char_large`): a closure per tried alternative, a frame
  per `or_`, failure recording per failed alternative.
- `kw_backtrack_label` spends about 60% in the bench's own
  `"label" ^ string_of_int i` (sprintf) per call; library changes show
  diluted there.
- Full profile: experiments/setup-report.md.

## Next Ideas
- See autoresearch.ideas.md.

### Run 2, batch 1: one-of-optional-direct - ir_geomean=792761.0 (KEEP)
- Timestamp: 2026-11-10
- Base: ec26906
- Candidate: 08511b19cfbb...
- Files: lib/parseff.ml
- Result: -5.13% vs baseline. one_of_char -20% to -24%, kw_backtrack_small -21%, stream_backtrack_64k -25%, minor words of one_of_char_large 1360122 -> 360072. Paired cycles ratio 0.877 (5 rounds). Commit 525bd8e.
- Insight: the closure per alternative and the frame push/pop per alternative were the cost of `one_of`; one frame restored between alternatives is enough.
- Next: the same single-frame idea for `or_` chains is not possible (binary), but `fold_right` and `sep_by ~at_least` still go through closures.

### Run 3, batch 1: repeat-frame-reuse - ir_geomean=815257.5 (RUNNER_UP, kept in run 5)
- Base: ec26906
- Candidate: 0a4d48e0ee5d...
- Files: lib/parseff.ml
- Result: -2.43% vs baseline. csv_lines_large -7.1%, arith_large -4.9%, many/end_by -3.7%. gap_csv_large 1.083 -> 1.006. fold_left no longer allocates a tuple per iteration.
- Insight: one frame and one handler per loop; the frame is reset per iteration (position, diagnostics length, kind word).

### Run 4, batch 1: cheaper-get-state - ir_geomean=814404.9 (RUNNER_UP, not combined)
- Base: ec26906
- Candidate: 907b49ffd0ba...
- Files: lib/parseff.ml
- Result: -2.54% vs baseline, but about half comes from `one_of` passing `st`, which run 2 supersedes. The cache part alone measured about -1.4% (824378.9 to 822593.4 in the worker's steps).
- Insight: `Domain.self` is a noalloc external but still a C call; the fast path can skip the `State.none` test by never caching `none` under the owner id.
- Next: re-derive the cache part on the new best.

### Run 5, batch 1: combine-one-of-and-repeat-frame - ir_geomean=772485.0 (KEEP)
- Base: 525bd8e
- Candidate: 0a4d48e0ee5d... applied with --3way, clean
- Result: -7.55% vs baseline, -2.56% vs run 2. Paired cycles ratio 0.9945 (5 rounds, range 0.947 to 1.008): equal within the 2% noise floor. Commit 5d19dd3.
- Insight: the two changes touch different combinators and add up almost exactly.

## Key Insights (batch 1)
- Frame push/pop and closures per alternative or per iteration were the main avoidable cost of the generic combinators.
- Cycles on this host: reference cases with unchanged code moved by up to 8% between two builds, so only the per-round geomean over all cases is usable.

### Run 6, batch 2: state-cache-fast-path - ir_geomean=757391.2 (KEEP)
- Timestamp: 2026-11-10
- Base: 5d19dd3
- Candidate: 243561d4df8f...
- Files: lib/parseff.ml
- Result: -1.95% vs batch base, -9.36% vs baseline. Paired cycles ratio 0.930 (7 rounds, 0.914 to 0.955). Commit 7a33702.
- Insight: the `State.none` test and a jump left the fast path; what remains is three loads, the `Domain.self` C call and a compare. Going further needs an unsafe primitive.

### Run 7, batch 2: cheap-failure-record - ir_geomean=771102.3 (RUNNER_UP, kept in run 9)
- Base: 5d19dd3
- Candidate: f3f4b82099fd...
- Result: -0.18% vs batch base. Recording a failure was already about 14 instructions plus 4 for the raise; the 75 in the setup profile included the handlers.
- Insight: in this workload a failure is never below the furthest position; the common cases are "advance an existing record" and "push at the same position".

### Run 8, batch 2: per-parse-setup - ir_geomean=762181.3 (RUNNER_UP, not combined)
- Base: 5d19dd3
- Candidate: 6e5cdf39f938...
- Result: -1.33% vs batch base; every small case 2-5% lower, 11 fewer minor words per parse, about 200 fewer instructions per parse. Conflicts with run 6 in the cache code.
- Insight: `install` (DLS.set plus a new cache slot, twice per parse) was about 170 instructions; a mutable slot per domain removes it. Caution: 3,100 to 4,200 instructions per iteration of the small cases are major GC slices, a step function of the allocation in the measured window; arith_small's -14.7% was mostly one slice fewer.
- Next: merge the mutable per-domain slot with the fast path of run 6.

### Run 9, batch 2: combine-cache-and-failure-record - ir_geomean=755965.8 (KEEP)
- Base: 7a33702
- Candidate: f3f4b82099fd... applied with --3way, clean
- Result: -0.19% vs run 6, -9.53% vs baseline. Paired cycles ratio 0.991, all 7 rounds below 1.0 (0.967 to 0.996). Commit 78cc86b.

## Key Insights (batch 2)
- Per-primitive overhead is now near its floor without unsafe primitives.
- Small cases carry a GC step effect: compare non-GC instructions when a small case moves by more than a few percent.

### Run 10, batch 3: primitive-entry-overhead - ir_geomean=724341.3 (KEEP)
- Timestamp: 2026-11-10
- Base: 78cc86b
- Candidate: 3e4b4984e209...
- Files: lib/parseff.ml
- Result: -4.18% vs batch base, -13.32% vs baseline. Paired cycles ratio 0.920 (7 rounds, 0.900 to 0.923). Commit ca8589c.
- Insight: per call, `peek_char` 187 -> 21 instructions (no `Some` allocation, table of 256 options), `consume "ab"` 315 -> 100 (no closure), `digit` 63 -> 36, `skip_whitespace` 64 -> 38, `char` 39 -> 34. The in-memory case needs one compare; refill and end of input moved to out-of-line slow functions.
- Dead end inside it: `Bytes.create` + `blit_string` for slices is slower than `String.sub` (blit is not inlined).

### Run 11, batch 3: per-parse-setup-merge - ir_geomean=748639.2 (RUNNER_UP, kept in run 13)
- Base: 78cc86b
- Candidate: 30170ce4bee9...
- Result: -0.97% vs batch base; 11 fewer minor words per parse; 140 to 170 fewer non-GC instructions per parse. Fast path of get_state identical in the disassembly.

### Run 12, batch 3: remaining-closure-paths - ir_geomean=755790.8 (RUNNER_UP, not combined)
- Base: 78cc86b
- Candidate: a55ee1ddc54a...
- Result: -0.02% vs batch base; only end_by_large moved (-1.03%). `or_` has nothing left to remove. `fold_right` was left alone: three behaviours depend on its frame layout.
- Insight: the closure direction is exhausted for what the benchmark covers.

### Run 13, batch 3: combine-primitives-and-setup - ir_geomean=717315.9 (KEEP)
- Base: ca8589c
- Candidate: 30170ce4bee9... applied with --3way, clean
- Result: -0.97% vs run 10, -14.16% vs baseline. Paired cycles ratio 0.986, 6 of 7 rounds below 1.0. Commit e846888.

## Key Insights (batch 3)
- The small primitives had more avoidable cost than the combinators after batches 1 and 2: allocation in `peek_char`, a closure in `consume`, and a refill-capable check on every call.
- `take_while` with a short match is now dominated by `String.sub` (about 100 instructions in C) and the scan-loop setup around the predicate closure call.

## Correction (2026-11-10, during batch 4): cycles ratios of runs 2, 6 and 10
- Cause: `best.exe` was copied from `_build/default` AFTER `./autoresearch.checks.sh`, which rebuilds in the dev profile (dune passes `-opaque`, so the library is not inlined into the bench). Candidate executables were copied after `./autoresearch.sh` (release). The three gates that used `best.exe` compared dev against release and favoured the candidate.
- Found by worker b4-c3: `best.exe` was 5941448 bytes, a release build of the same commit 6009800.
- Redone with release builds on both sides (7 rounds each): run 2 0.9348 (was 0.8774), run 6 0.9944 (was 0.9297), run 10 0.9636 (was 0.9200). Runs 5, 9 and 13 already compared two release builds and stand (0.9945, 0.9911, 0.9860).
- Decisions unchanged: no kept change loses in cycles. Runs 5, 6, 9 and 13 are equal within the 2% noise floor; runs 2 and 10 are real gains in time.
- Rule from now on: copy the candidate and best executables right after `./autoresearch.sh`, before the checks; `best.exe` is now the release build of e846888.

### Run 14, batch 4: list-build-in-order - ir_geomean=702081.8 (DISCARD, constraint)
- Timestamp: 2026-11-10
- Base: e846888
- Candidate: ce42c99cd3c8...
- Result: -2.12% instructions, but paired cycles ratio 1.042 (7 rounds, 1.018 to 1.051; release builds on both sides). Single cases up to +17% in cycles (err_json_unclosed_1k, stream_json_64k, json_generic_large). Minor words -3 per element.
- Insight: in-order construction needs `caml_initialize` per element (tail-modulo-cons destination write) or deep recursion; both cost more time than a second young allocation plus `List.rev`. Fewer instructions and less allocation did not mean less time. This is the first candidate the cycles gate stopped.
- Next: do not retry without a way to write the destination cell without the barrier.

### Run 15, batch 4: binary-utf8-fast-path - ir_geomean=712825.3 (RUNNER_UP, kept in run 17)
- Base: e846888
- Candidate: 36f5aea18a05...
- Result: -0.63%; tlv_10x -7.9%, stream_be_int32_4k -9.2%; cycles ratio 1.0006 overall, target cases 0.90 to 0.94.
- Insight: per call, Utf8.char on ASCII 127 -> 76, Utf8.letter 151 -> 74, BE.any_double 109 -> 88. Utf8.char on a 2-byte character got 8 instructions slower (127 -> 135).

### Run 16, batch 4: streaming-refill-cost - ir_geomean=707003.3 (KEEP)
- Base: e846888
- Candidate: e4328e9f9446... (b4-c3b)
- Result: -1.44%; streaming cases -2% to -16% in instructions; paired cycles ratio 0.987. Commit 0d9ebf4.
- Insight: counting newlines in dropped bytes one byte at a time was the largest refill cost (29% of stream_be_int32_4k). The first version used `%caml_string_get64u` and measured 705071.4; the coordinator asked for the public `String.get_int64_ne`, which costs 0.27% of the geomean.
- Not done: the copy of the kept part on each refill; in-place compaction is the October dead end.

### Run 17, batch 4: combine-streaming-and-binary-utf8 - ir_geomean=702114.4 (KEEP)
- Base: 0d9ebf4
- Candidate: 36f5aea18a05... applied with --3way, clean
- Result: -0.69% vs run 16, -15.98% vs baseline. Paired cycles ratio 0.999 (0.985 to 1.014): equal. Commit e55256d.

## Key Insights (batch 4)
- Instruction count and time parted for the first time (run 14). The cycles gate is necessary, not a formality.
- What remains in the large cases is mostly outside the library: number conversion, `String.sub`, list allocation and GC.

### Run 18, batch 5: short-slice - ir_geomean=690811.0 (KEEP)
- Timestamp: 2026-11-10
- Base: e55256d
- Candidate: a740813f5732...
- Result: -1.61%; csv_lines_large -5.7%, tlv_10x -4.6%; paired cycles ratio 0.963 (7 rounds, 0.947 to 0.994). Commit 1af4924.
- Insight: `String.sub` for 2 to 8 bytes is dominated by call overhead; an unrolled byte copy into `Bytes.create` wins, a loop copy and word copies lose. The copy reads with `String.unsafe_get`: the caller's range invariant replaces the check `String.sub` made. Flag for the code review.

### Run 19, batch 5: loop-iteration-cost - ir_geomean=698478.0 (RUNNER_UP, kept in run 21)
- Base: e55256d
- Candidate: bed71686ea2c...
- Result: -0.52%; `many` loop body 34 -> 28 instructions. Conditional stores of the kind word and diag_len cost more than the unconditional ones.

### Run 20, batch 5: choice-failure-path - ir_geomean=698398.6 (RUNNER_UP, not combined)
- Base: e55256d
- Candidate: 8a705f851783...
- Result: -0.53%, of which 0.42% comes from setting `frames_top` directly in the choice combinators, which removes the `Invalid_argument` consistency check of `pop_rewind_frame`. Not combined: a safety net for 0.4% of instructions that the cycles gate cannot confirm. The `retry_frame` part alone is -0.11%.

### Run 21, batch 5: combine-short-slice-and-loop - ir_geomean=687145.1 (KEEP)
- Base: 1af4924
- Candidate: bed71686ea2c... applied with --3way, clean
- Result: -0.53% vs run 18, -17.77% vs baseline. Paired cycles ratio 0.994 (0.981 to 1.006): equal. Commit 741976b.

## Stop (2026-11-10)
- Reason: time budget. 94 minutes used when batch 5 was measured; a sixth batch could not finish within 120.
- Final: ir_geomean 835603.4 -> 687145.0 (-17.77%), 10 kept library commits, 20 experiments, 0 plateau batches.
- Final checks on 741976b: `./autoresearch.sh` exit 0 (687145.0), `./autoresearch.checks.sh` exit 0, 14 suites.
- Baseline to best in user-mode cycles, release builds on both sides, 7 rounds: median 0.820 (0.799 to 0.824). Largest gains: one_of_char 0.66 to 0.69, stream_backtrack_64k 0.68, optional_small 0.70, stream_be_int32_4k 0.71. Smallest: end_by_large 0.94, json_optimized_small 0.94.
- Instruction gap of `sep_by` against the hand loop: JSON 1.04/1.09 -> 1.02/0.99, CSV 1.08/1.08 -> 1.04/1.00.
