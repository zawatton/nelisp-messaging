#!/bin/sh
# Run every package's ERT tests on NeLisp and on GNU Emacs.
# Fails on any failure, and when a run reports zero tests.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
nelisp=${NELISP:-nelisp}
emacs=${EMACS:-emacs}
# ERT for NeLisp is the compatibility file of the NeLisp source tree.
compat=${NELISP_COMPAT:-}
if [ -z "$compat" ]; then
    launcher=$(readlink -f -- "$(command -v "$nelisp")") || exit 1
    source_root=$(cat "$(dirname -- "$launcher")/source-root" 2>/dev/null)
    case $source_root in /*) ;; *) source_root=$(dirname -- "$launcher")/$source_root ;; esac
    # The installed source tree, else a nelisp checkout next to this one.
    for d in "$source_root/standalone-compat" "$root/../nelisp/standalone-compat"; do
        [ -f "$d/ert.el" ] && { compat=$d; break; }
    done
fi
[ -f "$compat/ert.el" ] || { echo "no ert.el in $compat; set NELISP_COMPAT" >&2; exit 1; }

# NL_TEST_PACKAGES limits the run, for example "nl-qr".
paths=
for d in "$root"/packages/*/src; do paths="$paths -L $d"; done
# nl-canvas-native uses the assembler of nl-ndarray.
ndarray=${NL_NDARRAY:-$root/../nl-ndarray/packages/nl-ndarray/src}
[ -d "$ndarray" ] && paths="$paths -L $ndarray"
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
status=0
total=0
for test in "$root"/packages/*/test/*-test.el; do
    case " ${NL_TEST_PACKAGES:-$(basename "$test" -test.el)} " in
        *" $(basename "$test" -test.el) "*) ;;
        *) continue ;;
    esac
    for impl in nelisp emacs; do
        log=$tmp/$impl.log
        if [ "$impl" = nelisp ]; then
            # shellcheck disable=SC2086
            "$nelisp" -Q --batch $paths -L "$compat" -l "$test" -f ert-run-tests-batch-and-exit >"$log" 2>&1
        else
            # shellcheck disable=SC2086
            "$emacs" -Q --batch $paths -l ert -l "$test" -f ert-run-tests-batch-and-exit >"$log" 2>&1
        fi
        rc=$?
        summary=$(grep '^Ran [0-9][0-9]* tests' "$log" | tail -n 1)
        n=$(printf '%s\n' "$summary" | sed -n 's/^Ran \([0-9]*\) tests.*/\1/p')
        echo "$impl $(basename "$test"): rc=$rc ${summary:-no summary}"
        if [ "$rc" -ne 0 ] || [ -z "$n" ] || [ "$n" -eq 0 ]; then
            status=1
            grep -aE 'FAILED|condition:|^    |rror' "$log" | head -n 20
            tail -n 5 "$log"
        else
            total=$((total + n))
        fi
    done
done
[ "$total" -gt 0 ] || status=1
echo "test.sh: $total test runs, status $status"
exit $status
