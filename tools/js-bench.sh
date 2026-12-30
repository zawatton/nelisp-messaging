#!/bin/sh
# Time tools/check/js-bench.js on node, GNU Emacs and NeLisp.
# env: NL_NODE, EMACS, NELISP, NELISP_COMPAT.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
js=$root/tools/check/js-bench.js
work=$(mktemp -d) || exit 1
trap 'rm -rf -- "$work"' EXIT
echo "== node"; "${NL_NODE:-node}" "$js"
ulimit -v 8388608 || exit 1
mkdir "$work/el"; cp "$root"/packages/nl-js/src/*.el "$work/el/"
"${EMACS:-emacs}" -Q --batch -L "$work/el" -f batch-byte-compile "$work"/el/*.el >/dev/null 2>&1
echo "== emacs"; "${EMACS:-emacs}" -Q --batch -L "$work/el" -l "$root/tools/check/js-run.el" "$js" 2>&1
echo "== nelisp"; "${NELISP:-nelisp}" -Q --batch -L "$root/packages/nl-js/src" ${NELISP_COMPAT:+-L "$NELISP_COMPAT"} \
    -l "$root/tools/check/js-run.el" "$js" 2>&1 | grep -av 'already compiled'
