#!/bin/sh
# Run the Lisp examples in the READMEs of the drawing packages on both runtimes,
# with three frames of every window they open.  EMACS and NELISP name the Lisps.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
cd "$tmp" || exit 1
set --
for dir in "$root"/packages/*/src; do set -- "$@" -L "$dir"; done
set -- "$@" -l "$root/tools/check/readme.el"
for p in nl-canvas nl-canvas-window nl-canvas-chart nl-canvas-3d nl-canvas-native nl-webgl nl-webgl-js; do
    set -- "$@" "$root/packages/$p/README.org"
done
status=0
for lisp in "${NELISP:-nelisp}" "${EMACS:-emacs}"; do
    timeout 120 "$lisp" -Q --batch "$@" >"$tmp/out" 2>&1 || status=1
    grep '^ok\|^FAIL' "$tmp/out" | sed "s|$root/packages/||"
    [ "$(grep -c '^ok' "$tmp/out")" -ge 7 ] || { echo "too few examples ran"; tail -n 3 "$tmp/out"; status=1; }
done
echo "readme-check.sh: status $status"
exit $status
