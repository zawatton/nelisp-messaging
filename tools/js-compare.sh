#!/bin/sh
# Run each program of tools/check/js (or the files given) in node and in nl-js
# and compare the output.  A negative control checks that a difference is seen.
# env: NL_NODE, NL_JS_BIN (default emacs; a nelisp binary also works).
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
node=${NL_NODE:-node}
# nl-js writes numbers and dates as en-US does; node follows the locale.
LC_ALL=en_US.UTF-8; export LC_ALL
bin=${NL_JS_BIN:-${EMACS:-emacs}}
work=$(mktemp -d) || exit 1
trap 'rm -rf -- "$work"' EXIT
[ "$#" -gt 0 ] || set -- "$root"/tools/check/js/*.js
ours() {
    (ulimit -v 8388608 && timeout 60 "$bin" -Q --batch -L "$root/packages/nl-js/src" \
        -L "$root/packages/nl-jsregexp/src" ${NELISP_COMPAT:+-L "$NELISP_COMPAT"} \
        -l "$root/tools/check/js-run.el" "$1" 2>/dev/null) | grep -av 'already compiled'
}
same=0 differ=0
for f in "$@"; do
    "$node" "$f" >"$work/node" 2>&1
    ours "$f" >"$work/ours"
    if cmp -s "$work/node" "$work/ours"; then same=$((same + 1))
    else
        differ=$((differ + 1)); echo "DIFF $(basename "$f")"
        diff "$work/node" "$work/ours" | head -n 6 | cut -c1-150
    fi
done
# Negative control: a program whose output must differ.
printf 'console.log(typeof process)\n' >"$work/control.js"
"$node" "$work/control.js" >"$work/node" 2>&1
ours "$work/control.js" >"$work/ours"
control=ok
cmp -s "$work/node" "$work/ours" && control=FAILED
[ -s "$work/ours" ] || control=FAILED
echo "js-compare: $same same, $differ different, negative control $control"
[ "$differ" -eq 0 ] && [ "$control" = ok ] && [ "$same" -gt 0 ]
