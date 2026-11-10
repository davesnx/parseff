# Setup report: autoresearch harness for 0.6.0 combinator work

Worktree: /home/me/workplace/davesnx/parseff/.workplace/worktrees/autoresearch-0.6.0
(branch autoresearch/perf-0.6.0-2026-11-10, base b720135). Nothing committed.
lib/ and test/ not changed.

## Files created
- bench/autoresearch/ar_bench.ml (rewritten from the October version)
- bench/autoresearch/dune (copied unchanged)
- autoresearch.sh, autoresearch.checks.sh (adapted)
- autoresearch.compare.sh (copied unchanged; wall-clock, still works)
- autoresearch.cycles.sh (new; paired user-mode cycles)
- autoresearch.md, autoresearch.ideas.md
- experiments/worklog.md, experiments/setup-report.md (this file)

Not created, as asked: autoresearch.jsonl, dashboard.

## Cases (35)
Small cases: 2000 iterations under callgrind. Large and streaming: 3.

In `ir_geomean` (31):
- 22 October cases, same names and grammars: json_generic_small,
  json_optimized_small, csv_generic_small, csv_fused_small, arith_small,
  tlv_10x, utf8_mixed, json_generic_large (`sep_by`, 20k numbers),
  csv_lines_large (`many` of `sep_by`, 20k lines x 10 fields), arith_large
  (`fold_left` + `or_`), stream_csv_lines_4k, stream_regex_words_4k,
  stream_be_int32_4k, stream_json_64k, kw_backtrack_small (`one_of` of 6
  `consume`), kw_backtrack_label (`one_of` of 6 labelled `satisfy`),
  json_value_backtrack, json_ctx_backtrack (`rec_`/`expect`/`context`),
  err_json_unclosed_1k, err_keyword_miss, err_stream_unclosed_4k,
  stream_backtrack_64k.
- many_digits_small / _large: `many` of (digits + skip whitespace), 10 / 20k
  numbers. Per-parse vs per-element cost of `many`.
- one_of_char_small / _large: `many` of `one_of` over 6 `char` alternatives,
  input cycles a..f, so on average 2.5 alternatives fail before one matches.
  Backtracking cost of `one_of`/`or_`.
- or_pair_large: `many` of `or_ (char 'x') (char 'y')`, 60k chars, half take
  the right branch.
- optional_small / _large: `many` of (`optional (char '-')`, digits, skip
  whitespace), 10 / 20k signed numbers, half have the sign.
- end_by_large: `end_by` (letters) (`char ';'`), 20k words.
- `fold_left` is covered by arith_small / arith_large (existing).

Reference, separate METRIC lines, not in the geomean (4):
ref_json_loop_small/_large (same grammar and same element functions as
json_generic_*, loop with `peek_char` + `char`), ref_csv_loop_small (as
csv_generic_small), ref_csv_loop_large (as csv_lines_large).

Result checks: every run compares the result with the expected value
(count, or a checksum of the parsed values for the new cases; failure cases
must return `Error`). `AR_CASE=check` runs every case once at startup;
`autoresearch.sh` runs it before measuring. In each callgrind run the case is
also run once before `fixed_iterations` starts.

## Baseline METRIC lines (`./autoresearch.sh`)
```
METRIC ir_json_generic_small=15102.1
METRIC mw_json_generic_small=140.0
METRIC ir_json_optimized_small=13255.4
METRIC mw_json_optimized_small=183.0
METRIC ir_csv_generic_small=9846.1
METRIC mw_csv_generic_small=138.0
METRIC ir_csv_fused_small=9358.2
METRIC mw_csv_fused_small=181.0
METRIC ir_arith_small=8625.0
METRIC mw_arith_small=86.0
METRIC ir_tlv_10x=6927.6
METRIC mw_tlv_10x=51.0
METRIC ir_utf8_mixed=4220.6
METRIC mw_utf8_mixed=31.0
METRIC ir_json_generic_large=23374855.0
METRIC mw_json_generic_large=200054.0
METRIC ir_csv_lines_large=68300165.3
METRIC mw_csv_lines_large=1739956.0
METRIC ir_arith_large=19084043.3
METRIC mw_arith_large=155934.0
METRIC ir_stream_csv_lines_4k=77825687.7
METRIC mw_stream_csv_lines_4k=1740560.0
METRIC ir_stream_regex_words_4k=179854237.3
METRIC mw_stream_regex_words_4k=8100414.0
METRIC ir_stream_be_int32_4k=12020116.0
METRIC mw_stream_be_int32_4k=500718.0
METRIC ir_stream_json_64k=24172196.7
METRIC mw_stream_json_64k=200658.0
METRIC ir_kw_backtrack_small=178665.1
METRIC mw_kw_backtrack_small=7464.0
METRIC ir_kw_backtrack_label=662602.0
METRIC mw_kw_backtrack_label=8070.0
METRIC ir_json_value_backtrack=935315.4
METRIC mw_json_value_backtrack=26728.0
METRIC ir_json_ctx_backtrack=1911984.3
METRIC mw_json_ctx_backtrack=84525.0
METRIC ir_err_json_unclosed_1k=249926.9
METRIC mw_err_json_unclosed_1k=2495.0
METRIC ir_err_keyword_miss=463393.0
METRIC mw_err_keyword_miss=19108.0
METRIC ir_err_stream_unclosed_4k=1950686.0
METRIC mw_err_stream_unclosed_4k=16025.0
METRIC ir_stream_backtrack_64k=23490896.3
METRIC mw_stream_backtrack_64k=1168835.0
METRIC ir_many_digits_small=11135.1
METRIC mw_many_digits_small=134.0
METRIC ir_many_digits_large=12245590.0
METRIC mw_many_digits_large=160054.0
METRIC ir_one_of_char_small=17100.3
METRIC mw_one_of_char_small=394.0
METRIC ir_one_of_char_large=51370433.3
METRIC mw_one_of_char_large=1360122.0
METRIC ir_or_pair_large=26891567.3
METRIC mw_or_pair_large=360058.0
METRIC ir_optional_small=13260.6
METRIC mw_optional_small=186.0
METRIC ir_optional_large=13510950.0
METRIC mw_optional_large=260056.0
METRIC ir_end_by_large=12230750.7
METRIC mw_end_by_large=154347.0
METRIC ir_ref_json_loop_small=14509.4
METRIC mw_ref_json_loop_small=135.0
METRIC ir_ref_json_loop_large=21479523.0
METRIC mw_ref_json_loop_large=240029.0
METRIC ir_ref_csv_loop_small=9090.4
METRIC mw_ref_csv_loop_small=129.0
METRIC ir_ref_csv_loop_large=63067733.3
METRIC mw_ref_csv_loop_large=2179923.0
METRIC gap_json_small=1.0408
METRIC gap_json_large=1.0882
METRIC gap_csv_small=1.0831
METRIC gap_csv_large=1.0830
METRIC ir_geomean=835603.4
```

## Determinism
Two runs of `./autoresearch.sh` on the final harness: `diff` of the output is
empty (byte-identical). An earlier build of the bench, before an unrelated
edit to the bench code, gave values that differ only in the last digits of
the large cases (for example json_generic_large 23374859.7 vs 23374855.0,
2e-7). So a change to the bench executable can move counts by about 1e-6;
a library change is far above that.

## A/A cycles noise floor
`./autoresearch.cycles.sh base_a.exe base_b.exe 5` (two copies of the same
build, core 7, about 0.1 s per run, 50 s total):
```
round 1 cycles_ratio=0.9865
round 2 cycles_ratio=1.0145
round 3 cycles_ratio=0.9813
round 4 cycles_ratio=1.0073
round 5 cycles_ratio=0.9896
METRIC cycles_ratio_median=0.9896
METRIC cycles_ratio_min=0.9813
METRIC cycles_ratio_max=1.0145
```
Per-round geomean: from -1.9% to +1.5%. Per case it is much worse: single-round ratios
from 0.58 to 1.95, per-case medians from 0.92 (json_value_backtrack,
ref_csv_loop_small) to 1.10 (stream_csv_lines_4k). A median below about
0.98 over 5 rounds is a real gain; between 0.98 and 1.02 it is noise. For a
small change, run 10 rounds.

## Checks
`./autoresearch.checks.sh`: exit 0, about 5 s. 14 test suites passed:
Allocations, CSS Parser, Capture, Combinators, Errors, Gaps, IP Address
Parser, JSON Parser, Parseff Domains, Parseff Primitives, Parseff.Utf8,
Streaming robustness, Streaming, binary. Checked again after the last bench
edit: exit 0.

## Runtime
`./autoresearch.sh`: about 22 s (21.7 s and 22.1 s), running 8 callgrind
cases in parallel (`AR_JOBS`). Sequential, it took 86 s. The longest single
case is stream_regex_words_4k. A failure exits non-zero: tested with
`AR_ITERS=x`, exit 123 from xargs.

## Profile
Method: callgrind with `--toggle-collect='*fixed_iterations*'`, paths
rewritten from `/workspace_root/` so `callgrind_annotate --auto=yes` finds
the source, self cost per source line, grouped by line range of
lib/parseff.ml. Inclusive costs are not usable: OCaml exceptions break
callgrind's call tracking (inclusive values above 100%). Line attribution of
inlined code is approximate; some cost lands on neighbouring lines (for
example `invalid_arg` at 355 and `cache := ...` at 312 show cost but do not
run in steady state; it is the compare or `Domain.self` load next to them).

Line ranges used: get_state = 296-313 and 438-441 plus every call-site line
`let st = get_state ()`; frame push = 334-349; frame pop/committed/set_kind
= 351-363; frame restore = 365-377, 1429-1430; or_ = 1542-1569; many =
1703-1767; sep_by = 1769-1822; optional = 1902-1903; one_of = 1944-1954;
scan = 1047-1077 and 1464-1475; have/char_at/slice/peek = 1-12, 616-645,
1444-1450; failure recording = 659-945 and 957; char/satisfy/consume
handlers = 966-1030.

Share of total instructions (3 iterations each):

| category | json_generic_large | csv_lines_large | one_of_char_large | optional_large | or_pair_large |
|---|---:|---:|---:|---:|---:|
| total Ir | 70.1M | 204.9M | 154.1M | 40.5M | 80.7M |
| outside parseff.ml (GC, alloc, stdlib, libc) | 72.8% | 37.3% | 46.7% | 46.2% | 65.7% |
| user code (ar_bench.ml lines, predicates) | 3.5% | 8.7% | 2.4% | 6.8% | 3.1% |
| take_while/skip_while scan loop + wrapper | 13.2% | 23.5% | - | 19.6% | - |
| get_state | 3.0% | 5.7% | 7.2% | 5.4% | 5.3% |
| rewind frame push | 1.3% | 5.5% | 9.3% | 5.1% | 7.7% |
| rewind frame pop/committed/set_kind | 0.5% | 2.0% | 6.3% | 2.6% | 3.9% |
| rewind frame restore | 0.0% | 0.2% | 2.1% | 0.5% | 0.8% |
| combinator body (handler, closure calls, acc) | sep_by 2.3% | sep_by 8.1%, many 0.6% | one_of 8.8%, or_ 2.8%, many 2.5% | optional 3.2%, many 3.2%, or_ 0.9% | many 4.8%, or_ 1.4% |
| failure recording (fail_*/far_*) | 0.1% | 1.3% | 5.7% | 1.4% | 2.6% |
| have/char_at/slice/peek | 1.7% | 6.0% | 4.6% | 2.9% | 3.6% |

What is outside parseff.ml:
- json_generic_large: strtod (`float_of_string`) about 25%, GC (oldify,
  major marking, sweep, shared heap alloc) about 26%, string allocation and
  `Bytes.sub` about 4%.
- csv_lines_large: `caml_alloc_string` 7.0%, `Bytes.sub` 6.4%, memcpy 3.0%,
  `caml_blit_bytes` 2.5%, `List.rev_append` 2.9%, `List.length` 1.5%, GC
  about 4%. These are the field string slices and the result lists.
- one_of_char_large, or_pair_large: GC about 30-45% (oldify_one,
  do_some_marking, pool_sweep, caml_shared_try_alloc). The 60k-element result
  list is promoted to the major heap; this is a property of the large input,
  not of the combinator. `caml_curry3` 2.5% in one_of_char_large comes from
  the bench's own `List.mapi (fun i c () -> ...)` alternatives.
- optional_large: `int_of_string` (parse_intnat) 13.7%.

Per-call estimates (line cost divided by execution count of a one-instruction
line in the same function):
- `get_state ()`: about 13 instructions per call (lib/parseff.ml:307-309 load
  the cache slot and compare `Domain.self ()`, 439-440 compare with
  `State.none`). It runs in every primitive (`char` 1441, `take_while` 1465,
  `skip_whitespace` 1478) and every combinator (`or_` 1543, `many` 1704,
  `sep_by` 1770). In csv_lines_large: about 880k calls, 11.7M instructions.
- Frame push (334-349): about 12-14 instructions (bounds check 337, three
  array stores 345-347, top update 348). Pop (351-355): about 5.
  `frame_committed` (358) and `set_frame_kind` (363) add 2-3 each on the
  failure path.
- `sep_by` loop body (1778-1802), per element in csv_lines_large: about 27
  instructions of its own, the biggest lines being `acc := v :: !acc` (1789,
  5.3M), `let start = st.pos` (1780, 3.2M, includes the handler setup of the
  `try`), `let acc = ref [first]` (1776, 2.2M), `sep ()` (1782, 1.5M) and
  `p ()` (1783, 1.4M) closure calls, the progress check (1785, 1.4M).
- Exception handler setup: OCaml pushes a trap frame at the `try`/`match ...
  with exception` line; it shows in the cost of 1545 (`match left ()`), 1556
  (`match right ()`), 1711 (`match p ()`), 1780-1781 (sep_by `try`). Each is
  a few instructions; it is not separable from the line's other work.
- Loop end by failure: each `sep_by` line in csv_lines_large ends when `sep`
  fails at '\n': about 45 instructions in `fail_int`/`far_*` (659-945) plus
  about 30 at `raise_notrace Fail` (886), per loop.
- `one_of` (1944-1954): `or_ p (fun () -> try_all rest) ()` (1952) costs
  7.6M (4.9%) in one_of_char_large, mostly allocating the closure per
  alternative; the `try_all` match (1945, 1951) another 5.1M. Per input char
  (180k chars): about 856 instructions, of which frames (push, pop, restore)
  about 152, get_state about 61, failure recording about 48, one_of body
  about 76.

Other findings:
- kw_backtrack_label: about 60% of its instructions are the bench's
  `"label" ^ string_of_int i`, computed per `satisfy` call (sprintf, memcpy,
  alloc). Kept unchanged for comparability with October; library changes
  show diluted there.
- `peek_char` allocates `Some c` per call: ref_csv_loop_large allocates more
  minor words (2.18M) than csv_lines_large (1.74M).
- Instruction gaps between combinators and hand loops are small (1.04-1.09).
  In cycles, csv_lines_large vs ref_csv_loop_large is about 1.18 (772-804M
  vs 659-681M cycles, 30 iterations, 3 runs, core 7) and JSON about 1.01. So
  the CSV combinator overhead costs more in cycles than in instructions
  (branch misses or the exception handler, not measured), and the cycles
  gate matters.

## Changes to the old harness and why
- `Parseff.Ok`/`Parseff.Error` no longer exist; results are
  `Stdlib.result`. Removed the `Ctx` shim (ctx.ml): `value`, `failed`,
  `failed_source` are now plain matches, and `json_ctx_backtrack` uses the
  real `Parseff.context` (October's shim made `context` a no-op, so this
  case now costs more).
- `Parseff.BE.any_uint8` became `Parseff.any_uint8`.
- Inputs are built lazily per case (`make`), so a single-case run builds only
  its own input; a validation run happens before `fixed_iterations`, so the
  first run (state setup) is no longer counted. The case record holds its
  iteration count; the bench prints `iters=` and `minor_words=`, and the
  script divides by that.
- `autoresearch.sh`: runs 8 callgrind cases in parallel (`AR_JOBS`), runs
  `AR_CASE=check` first, prints `mw_*` and `gap_*`, excludes `ref_*` from the
  geomean, cleans up with `command rm`.
- `autoresearch.checks.sh`: same three commands; the dune lock variable is
  exported for all three (October set it only for the first).
- Wall-clock geomean (default bench mode) now excludes `ref_*` too.
- New `AR_CALIBRATE=<seconds>` mode and `autoresearch.cycles.sh`.

## What I could not do or did not do
- The cycles script includes process start-up and input generation in each
  measurement (perf counts the whole process). With about 0.1 s of work per
  run this is a few percent and the same for both builds, so it pulls
  ratios slightly towards 1.0. Not subtracted.
- Exception handler setup cost could not be separated from the other work on
  the same source line; the numbers above are by line.
- Inclusive (call-tree) costs are not usable for OCaml with exceptions under
  callgrind; the profile uses self cost by line and function only.
- The baseline executable is at
  /tmp/claude-2020/-home-me-workplace-davesnx-parseff/2cb0cfb6-1884-4cc6-a935-8a5e2b7c8a58/scratchpad/base_a.exe
  (session scratchpad, temporary). Copy it somewhere stable, or rebuild from
  b720135 plus the harness, before the first cycles comparison.
