#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
export DUNE_CONFIG__GLOBAL_LOCK=disabled
opam exec --switch=/home/me/workplace/davesnx/parseff/.workplace/worktrees/inline-audit -- dune build --root . --profile=release ./bench/autoresearch/ar_bench.exe
exe=./_build/default/bench/autoresearch/ar_bench.exe
AR_CASE=check "$exe"
out=$(mktemp -d)
trap 'command rm -rf "$out"' EXIT
cases=$(AR_CASE=list "$exe")
export exe out
printf '%s\n' $cases | xargs -P "${AR_JOBS:-8}" -I{} bash -c \
  'AR_CASE={} valgrind --tool=callgrind --callgrind-out-file="$out/{}.cg" --toggle-collect="*fixed_iterations*" "$exe" > "$out/{}.out" 2> "$out/{}.log" || { cat "$out/{}.log" >&2; exit 1; }'
declare -A ir
logsum=0
count=0
for c in $cases; do
  n=$(awk -F= '/^iters=/{print $2}' "$out/$c.out")
  mw=$(awk -F= '/^minor_words=/{print $2}' "$out/$c.out")
  total=$(awk '/^summary:/{print $2}' "$out/$c.cg")
  per=$(awk -v t="$total" -v n="$n" 'BEGIN{printf "%.1f", t/n}')
  ir[$c]=$per
  echo "METRIC ir_$c=$per"
  echo "METRIC mw_$c=$mw"
  case "$c" in
    ref_*) ;;
    *)
      logsum=$(awk -v s="$logsum" -v v="$per" 'BEGIN{printf "%.10f", s+log(v)}')
      count=$((count + 1))
      ;;
  esac
done
gap() {
  awk -v a="${ir[$2]}" -v b="${ir[$3]}" -v n="$1" 'BEGIN{printf "METRIC %s=%.4f\n", n, a/b}'
}
gap gap_json_small json_generic_small ref_json_loop_small
gap gap_json_large json_generic_large ref_json_loop_large
gap gap_csv_small csv_generic_small ref_csv_loop_small
gap gap_csv_large csv_lines_large ref_csv_loop_large
awk -v s="$logsum" -v n="$count" 'BEGIN{printf "METRIC ir_geomean=%.1f\n", exp(s/n)}'
