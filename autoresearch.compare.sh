#!/bin/bash
set -euo pipefail
best="$1"
cand="$2"
rounds="${3:-4}"
core="${AR_CORE:-7}"
for i in $(seq "$rounds"); do
  b=$(taskset -c "$core" "$best" | awk -F= '/geomean/{print $2}')
  c=$(taskset -c "$core" "$cand" | awk -F= '/geomean/{print $2}')
  awk -v b="$b" -v c="$c" -v i="$i" 'BEGIN{printf "round %d best=%s cand=%s ratio=%.4f\n", i, b, c, c/b}'
done
