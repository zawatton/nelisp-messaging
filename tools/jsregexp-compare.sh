#!/bin/sh
# Compare nl-jsregexp with node's RegExp on listed and generated cases: match
# or not, the indices of every group, named groups and syntax errors; and on
# every General_Category, Script and Script_Extensions value over all code
# points.  The Lisp runs have the runtime's Unicode functions removed.
# Environment: NL_SEED (1), NL_CASES random cases (3500), NL_JOBS parts run at
# once (8), NL_IMPLS ("nelisp emacs"), NL_PROPS=0 skips the properties,
# NL_TAMPER=1 changes one result of each part and must make the run fail.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
pkg=$root/packages/nl-jsregexp
seed=${NL_SEED:-1}
count=${NL_CASES:-3500}
jobs=${NL_JOBS:-8}
node=${NODE:-node}
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
# node needs more address space than the limit the Lisp runs get.
"$node" "$pkg/test/compare.mjs" "$tmp" "$seed" "$count" "$jobs" || exit 1
status=0
for impl in ${NL_IMPLS:-nelisp emacs}; do
    case $impl in nelisp) bin=${NELISP:-nelisp} ;; *) bin=${EMACS:-emacs} ;; esac
    j=0
    while [ "$j" -lt "$jobs" ]; do
        (ulimit -v 8388608; exec "$bin" -Q --batch -L "$pkg/src" \
            --eval "(defvar nl-jsregexp-compare-file \"$tmp/cases-$j.el\")" \
            -l "$pkg/test/compare.el") >"$tmp/$impl-$j.txt" 2>"$tmp/$impl-$j.err" &
        eval "pid$j=\$!"
        j=$((j + 1))
    done
    j=0
    : >"$tmp/$impl.diff"
    while [ "$j" -lt "$jobs" ]; do
        eval "wait \$pid$j" || { echo "$impl part $j: exit status $?"; tail -n 3 "$tmp/$impl-$j.err"; status=1; }
        grep '^[0-9]' "$tmp/$impl-$j.txt" >"$tmp/got-$j.txt"
        if [ -n "${NL_TAMPER:-}" ] && [ "$j" -eq 0 ]; then
            # Change the first match of the first part.
            awk '!done && / M / { sub(/M [0-9]+/, "M 999"); done = 1 } { print }' \
                "$tmp/got-$j.txt" >"$tmp/got" && mv "$tmp/got" "$tmp/got-$j.txt"
        fi
        diff "$tmp/expected-$j.txt" "$tmp/got-$j.txt" | grep '^[<>]' >>"$tmp/$impl.diff"
        j=$((j + 1))
    done
    total=$(cat "$tmp"/expected-*.txt | wc -l)
    bad=$(sed 's/^[<>] \([0-9]*\).*/\1/' "$tmp/$impl.diff" | sort -u | grep -c .)
    echo "$impl: $((total - bad))/$total cases agree"
    if [ "$bad" -ne 0 ]; then
        status=1
        # The first few differing cases: number, pattern, flags, input, start.
        sed 's/^[<>] \([0-9]*\).*/\1/' "$tmp/$impl.diff" | sort -un | head -n "${NL_SHOW:-4}" |
            while read -r id; do
                "$node" -e 'const c=require(process.argv[1])[process.argv[2]];console.log(process.argv[2], JSON.stringify(c))' \
                    "$tmp/index.json" "$id" 2>/dev/null
                grep "^[<>] $id " "$tmp/$impl.diff" | head -n 3
            done
    fi
done
if [ "${NL_PROPS:-1}" != 0 ]; then
    "$node" "$pkg/test/props.mjs" "$tmp" || exit 1
    for impl in ${NL_IMPLS:-nelisp emacs}; do
        case $impl in nelisp) bin=${NELISP:-nelisp} ;; *) bin=${EMACS:-emacs} ;; esac
        pids=
        for kind in gc sc scx; do
            (ulimit -v 8388608; exec "$bin" -Q --batch -L "$pkg/src" \
                --eval "(defvar nl-jsregexp-props-file \"$tmp/names-$kind.el\")" \
                -l "$pkg/test/props.el") >"$tmp/$impl-$kind.txt" 2>"$tmp/$impl-$kind.err" &
            pids="$pids $!"
        done
        for pid in $pids; do wait "$pid" || { echo "$impl properties: failed"; status=1; }; done
        for kind in gc sc scx; do
            grep "^$kind " "$tmp/$impl-$kind.txt" >"$tmp/got.txt"
            if [ -n "${NL_TAMPER:-}" ]; then sed -i '1s/-/-1/' "$tmp/got.txt"; fi
            total=$(wc -l <"$tmp/expected-$kind.txt")
            bad=$(diff "$tmp/expected-$kind.txt" "$tmp/got.txt" | grep '^[<>]' |
                      awk '{ print $3 }' | sort -u | grep -c .)
            echo "$impl $kind: $((total - bad))/$total names agree over all code points"
            [ "$bad" -eq 0 ] || status=1
        done
    done
fi
echo "jsregexp-compare.sh: seed $seed, status $status"
exit $status
