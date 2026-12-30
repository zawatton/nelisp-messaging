#!/bin/sh
# Check the PNG writer and reader of nl-canvas against python3 (zlib, struct).
# NL_TAMPER=png changes one recorded hash and must make it fail.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
status=0
for impl in ${NL_IMPLS:-nelisp emacs}; do
    case $impl in nelisp) bin=${NELISP:-nelisp} ;; *) bin=${EMACS:-emacs} ;; esac
    dir=$tmp/$impl
    mkdir "$dir" && python3 -I "$root/tools/check/png.py" make "$dir" || exit 1
    NL_PNG_DIR=$dir "$bin" -Q --batch -L "$root/packages/nl-canvas/src" \
        -l "$root/tools/check/png-emit.el" >"$tmp/log" 2>&1 \
        || { echo "$impl: emit failed"; tail -n 5 "$tmp/log"; status=1; continue; }
    if [ "${NL_TAMPER:-}" = png ]; then
        sed -i '1s/.$/x/' "$dir/hashes.txt"
    fi
    printf '%s ' "$impl"
    python3 -I "$root/tools/check/png.py" check "$dir" || status=1
done
echo "independent-png.sh: status $status"
exit $status
