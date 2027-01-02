#!/bin/bash
# nl-run.sh FILE.el...: load files on the prebuilt NeLisp with all packages and nl-ndarray in the load path.
. "${NL_WORK:-/tmp/nl}/env"; r=$(cd "$(dirname "$0")/../.." && pwd); l=()
for d in "$r"/packages/*/src "$NL_NDARRAY"; do l+=(-L "$d"); done; for f in "$@"; do l+=(-l "$f"); done
exec timeout "${T:-110}" "$NELISP" -Q --batch "${l[@]}"
