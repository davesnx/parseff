#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
export DUNE_CONFIG__GLOBAL_LOCK=disabled
dune() { opam exec --switch=/home/me/workplace/davesnx/parseff -- dune "$@"; }
dune build --root . @fmt
dune build --root . --profile=dev
dune build --root . @runtest --force
