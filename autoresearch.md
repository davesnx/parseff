# Autoresearch: parseff generic combinator overhead

## Objective
Reduce the CPU cost of parseff's generic combinators (`sep_by`, `many`, `or_`,
`optional`, `one_of`, `fold_left`, `end_by`) and the fixed cost of each public
primitive (`get_state ()`, rewind frame push and pop, exception handler per
iteration, closure calls, progress check), without changing behaviour or the
public API. The fused primitives (`sep_by_take_span` and similar) are not the
target.

Workload: `bench/autoresearch/ar_bench.ml`, 35 cases. 31 cases count in the
primary metric: the 22 cases of the October session (same names) and 9 new
combinator cases (`many_digits_*`, `one_of_char_*`, `or_pair_large`,
`optional_*`, `end_by_large`). 4 reference cases (`ref_*`) parse the same
grammar as `json_generic_*` and `csv_*` with a hand loop of `peek_char`,
`char` and `take_while`. They are the yardstick for the combinator overhead
and are not in the primary metric. Each case checks its result on every run
(count or checksum), and `AR_CASE=check` runs every case once before the
measurement.

## Metrics
- **Primary**: `ir_geomean`: callgrind instructions per iteration, geometric
  mean over the 31 non-reference cases. Lower is better. Collection is limited
  to `fixed_iterations`, so input generation and the first (validation) run
  are not counted. Deterministic: two runs give identical output.
- **Secondary** (all printed by `./autoresearch.sh`):
  - `ir_<case>`: instructions per iteration for each case, including `ir_ref_*`.
  - `mw_<case>`: minor words allocated per iteration (`Gc.minor_words`).
  - `gap_json_small`, `gap_json_large`, `gap_csv_small`, `gap_csv_large`:
    `ir` of the combinator version divided by `ir` of the hand loop
    (`json_generic_*` / `ref_json_loop_*`, `csv_generic_small` /
    `ref_csv_loop_small`, `csv_lines_large` / `ref_csv_loop_large`). Lower is
    better; 1.0 means the combinators cost nothing over the hand loop.
  - `cycles_ratio_median`: user-mode cycles of a candidate over the best
    build, from `./autoresearch.cycles.sh` (below). Below 1.0 is faster.
  - Wall-clock `geomean` (ops/s or MB/s, higher is better) from
    `./autoresearch.compare.sh`.

## How to Run
- `./autoresearch.sh`: builds `ar_bench.exe` (release profile), runs the
  startup check, then runs each case under callgrind (8 in parallel; set
  `AR_JOBS` to change) and prints `METRIC name=value` lines. About 22 s. Exits
  non-zero when the build, a result check or a callgrind run fails.
- `./autoresearch.checks.sh`: format check, dev build, full test suite with
  `--force` (14 suites, including test_capture.ml and test_allocations.ml).
  About 5 s.
- Paired cycles gate: keep a copy of the best executable outside `_build`
  before you build a candidate, for example
  `cp _build/default/bench/autoresearch/ar_bench.exe /path/best.exe`. Then
  `./autoresearch.cycles.sh /path/best.exe /path/cand.exe 5`. It calibrates a
  fixed iteration count per case on the best executable (about 0.1 s per run,
  `AR_CYCLES_BUDGET`), then for each round runs every case on both
  executables under `perf stat -e cycles:u`, pinned with `taskset` to core
  `AR_CORE` (default 7), alternating which executable runs first. It prints
  the per-round geometric mean ratio (candidate/best, non-reference cases),
  per-case median/min/max ratios, and `METRIC cycles_ratio_median`. About
  50 s for 5 rounds.
- Wall-clock: `./autoresearch.compare.sh /path/best.exe /path/cand.exe 4`
  (unchanged from October; 0.25 s per case per round, `AR_BUDGET`).
- One case by hand: `AR_CASE=<name> [AR_ITERS=n] ar_bench.exe` prints
  `iters=` and `minor_words=`. `AR_CASE=list` lists the cases.
- Profile one case: `AR_CASE=<name> valgrind --tool=callgrind
  --toggle-collect='*fixed_iterations*' --callgrind-out-file=x.cg
  ar_bench.exe`, then replace `/workspace_root/` with the worktree path in
  `x.cg` (`sed`) and run `callgrind_annotate --auto=yes x.cg` for line costs.
  Inclusive costs are wrong for OCaml code with exceptions; use self costs.
- Do not run two measurements (cycles or wall-clock) at the same time. The
  callgrind runs are not affected by load.

## Files in Scope
- `lib/parseff.ml`: the runtime and all combinators.
- `lib/parseff.mli`: only for an internal attribute (`[@inline]`) or a doc
  fix. No public API change.

## Off Limits
- `bench/autoresearch/*`, `autoresearch.*`, `experiments/*`: harness and
  state, coordinator only.
- `test/*`: must pass unchanged.
- The public API and documented behaviour, including error positions,
  expected sets, context chains, diagnostics and streaming behaviour.

## Constraints
- All tests pass unchanged (`./autoresearch.checks.sh`), including the
  allocation bounds in test/test_allocations.ml and test/test_capture.ml.
- No new dependencies. No code comments (repository rule).
- Correct with several domains (test/test_domains.ml) and with interleaved
  parses on one domain (test/test_streaming_robust.ml).
- A kept result must not lose in the paired cycles comparison
  (`cycles_ratio_median` <= 1.0 over 5 rounds). The A/A noise floor is from
  -1.9% to +1.5% per round on the geometric mean and much larger per case (see
  experiments/worklog.md), so a per-case ratio alone is not evidence.
- Do not change the `ref_*` cases or any bench code to win.

## Stop Conditions
- Target: none
- Maximum experiments: 30
- Plateau: 3 consecutive batches without improvement
- Time budget: 2 hours
- Parallel experiments: 3

## What's Been Tried

### October session, older base (19e757b, before 0.5.0)
Kept, in order: cache (domain id, state) to skip `Domain.DLS.get` (-10.3%);
count newlines in dropped streaming bytes (-3.4%); rewind frames in an int
array, no `caml_modify` (-6.3%); `raise_notrace` for internal parse failures
(-0.1%, +3.6% wall-clock with `OCAMLRUNPARAM=b`). Total -18.9% instructions,
+20.6% wall-clock. All four are in the current base.

Dead ends: tighter scan loops and unrolling (the loop is about 12
instructions per byte; no flambda, so predicates stay closure calls);
tail-recursive repeat loops (refs were already unboxed, 13-25 instructions
saved per element); streaming buffer reuse (three versions: fewer
instructions but slower wall-clock). Batch 4 candidates (per-parse setup,
`Bytes.create`+blit slices, `or_` frame reuse) had 1-2% fewer instructions
but lost in wall-clock; an A/A run showed that differences of this size were
code layout on that host. Hardware counters were not available then; they
are now (`autoresearch.cycles.sh`).

### This session (base b720135, 2026-11-10)
Baseline `ir_geomean=835603.4`. The value is not comparable with October's
547092.4: the case set grew from 22 to 31 cases, the first run of each case
is no longer counted, and `json_ctx_backtrack` now uses the real
`Parseff.context` (October used a no-op shim).

Profile findings that drive the first hypotheses (details in
experiments/worklog.md):
- `get_state ()` (`State.current`, lib/parseff.ml:306-313, plus the
  `State.none` check at 438-441) costs about 13 instructions per call (estimate from line
  costs) and runs once per primitive and once per combinator call: 5-7% of
  `csv_lines_large`, `one_of_char_large`, `optional_large`, `or_pair_large`.
- Rewind frames (`push_rewind_frame` 334-349, `pop_rewind_frame` 351-355,
  `frame_committed`/`set_frame_kind` 357-363, restore 365-377): about 12-14
  instructions per push and 5 per pop. 7.7% of `csv_lines_large`, 18% of
  `one_of_char_large` (each failed alternative pushes, restores and pops).
- `one_of` (1944-1954) allocates a closure `fun () -> try_all rest` per
  alternative tried and goes through `or_`: 8.8% of `one_of_char_large` in
  its own lines plus the `or_` body (1542-1569) 2.8%.
- Failure recording (`fail_int`/`far_*`, 659-945) when a loop ends or an
  alternative fails: about 45 instructions per failure in `fail_*`/`far_*`
  plus about 30 at `raise_notrace Fail` (886) in `csv_lines_large`; 5.7% of
  `one_of_char_large`.
- The large cases spend 35-73% outside lib/parseff.ml: `float_of_string`,
  `int_of_string`, string slices, and GC (the result list of 20k-60k
  elements is promoted). Gains on combinators show diluted there.

### This session (2026-11-10, base b720135, baseline ir_geomean=835603.4)
Kept, in order: 525bd8e `one_of`/`optional` on one rewind frame, no closure per alternative (-5.1%);
5d19dd3 one frame and one handler per `many`/`sep_by`/`fold_left` loop (-7.6% cumulative);
7a33702 no-parse state off the fast path of the state lookup (-9.4%);
78cc86b inline advance of the furthest-failure record (-9.5%);
ca8589c one-compare in-memory fast path for `char`, `satisfy`, `peek_char`, `digit`, `any_char`,
`end_of_input`, `skip_whitespace`, no `Some` allocation in `peek_char`, no closure in `consume` (-13.3%);
e846888 two state slots per domain, no DLS.set or slot allocation per parse, no `until_end` closure (-14.2%).
Each kept change passed the paired cycles gate (ratios 0.88, 0.99, 0.93, 0.99, 0.92, 0.99).

Dead ends and limits found: recording a failure is already about 14 instructions; `or_` has nothing left
to remove; `fold_right` depends on its per-element frames (commit rewinds two elements, `f` raising `Fail`
falls back, streaming pin); `Bytes.create` + `blit_string` is slower than `String.sub`; the state lookup
cannot get below three loads, a `Domain.self` C call and a compare without unsafe primitives; small cases
carry 3,100 to 4,200 instructions of major GC slices per iteration that move in steps with allocation.
Not combined: remaining-closure-paths (b3-c2 patch: `end_by` and `sep_by ~at_least` on the single-frame
loop, -0.02%).
Batches 4 and 5: 0d9ebf4 count dropped newlines eight bytes per step with `String.get_int64_ne`, reuse a
per-source regex buffer (-15.4%); e55256d fast paths for the binary readers and the UTF-8 primitives (-16.0%);
1af4924 slices of 2 to 8 bytes with an unrolled byte copy (-17.3%); 741976b repeat frame base computed once
per loop (-17.8%). Final ir_geomean=687145.0. Baseline to best in cycles: 0.820.

More dead ends: building result lists in order (tail-modulo-cons or bounded recursion) cuts instructions
by 2.1% and allocation by 3 words per element but LOSES 4% in cycles (`caml_initialize` per element);
conditional stores in the repeat frame reset cost more than unconditional ones; a loop copy or word copies
for short slices are slower than `String.sub`.
Measurement rule learned: `./autoresearch.checks.sh` rebuilds `_build/default` in the dev profile (library
not inlined into the bench). Copy executables for the cycles gate right after `./autoresearch.sh`.
Not combined, patches kept under .workplace/autoresearch-0.6.0/batches/: b3-c2 (end_by, sep_by ~at_least),
b5-c3 (choice failure path; removes a consistency check).

