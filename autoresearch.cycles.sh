#!/bin/bash
set -euo pipefail
if [ $# -lt 2 ]; then
  echo "usage: $0 <best_exe> <cand_exe> [rounds]" >&2
  exit 2
fi
best=$(realpath "$1")
cand=$(realpath "$2")
rounds="${3:-5}"
core="${AR_CORE:-7}"
budget="${AR_CYCLES_BUDGET:-0.1}"
out=$(mktemp -d)
trap 'command rm -rf "$out"' EXIT
cases=$(AR_CASE=list "$best")
declare -A iters
for c in $cases; do
  iters[$c]=$(AR_CASE="$c" AR_CALIBRATE="$budget" taskset -c "$core" "$best" | awk -F= '/^calibrated=/{print $2}')
done
cycles() {
  AR_CASE="$2" AR_ITERS="${iters[$2]}" taskset -c "$core" \
    perf stat -x, -e cycles:u -o "$out/perf" "$1" > /dev/null
  awk -F, '$3 ~ /^cycles/{print $1}' "$out/perf"
}
: > "$out/ratios"
for i in $(seq "$rounds"); do
  logsum=0
  count=0
  for c in $cases; do
    if [ $((i % 2)) -eq 1 ]; then
      b=$(cycles "$best" "$c")
      k=$(cycles "$cand" "$c")
    else
      k=$(cycles "$cand" "$c")
      b=$(cycles "$best" "$c")
    fi
    r=$(awk -v b="$b" -v k="$k" 'BEGIN{printf "%.6f", k/b}')
    echo "$c $r" >> "$out/ratios"
    case "$c" in
      ref_*) ;;
      *)
        logsum=$(awk -v s="$logsum" -v r="$r" 'BEGIN{printf "%.10f", s+log(r)}')
        count=$((count + 1))
        ;;
    esac
  done
  ratio=$(awk -v s="$logsum" -v n="$count" 'BEGIN{printf "%.4f", exp(s/n)}')
  echo "$ratio" >> "$out/rounds"
  echo "round $i cycles_ratio=$ratio"
done
for c in $cases; do
  awk -v c="$c" '$1 == c {print $2}' "$out/ratios" | sort -g |
    awk -v c="$c" '{a[NR]=$1} END{printf "case %s median=%.4f min=%.4f max=%.4f\n", c, a[int((NR+1)/2)], a[1], a[NR]}'
done
sort -g "$out/rounds" |
  awk '{a[NR]=$1} END{printf "METRIC cycles_ratio_median=%.4f\nMETRIC cycles_ratio_min=%.4f\nMETRIC cycles_ratio_max=%.4f\n", a[int((NR+1)/2)], a[1], a[NR]}'
