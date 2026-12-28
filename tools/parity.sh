#!/bin/sh
# Compare the old nelisp-line code with the packages on seeded random input.
# NL_OLD: nelisp-line checkout.  NL_KINDS, NL_CASES, NL_SEED, NL_IMPLS narrow
# or vary the run.  NL_PARITY_TAMPER=1 (or a kind) must make it fail.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
old=${NL_OLD:-$root/../nelisp-line}
[ -f "$old/lisp/nelisp-line-thrift.el" ] || { echo "no old code in $old; set NL_OLD" >&2; exit 1; }
# Copy the old sources, so that no .elc is read or written there.
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
mkdir -p "$tmp/lisp" "$tmp/vendor/qrencode" || exit 1
for f in thrift crypto qr; do cp "$old/lisp/nelisp-line-$f.el" "$tmp/lisp/" || exit 1; done
cp "$old/vendor/qrencode/qrencode.el" "$tmp/vendor/qrencode/" || exit 1
paths="-L $root/tools/check -L $tmp/lisp"
for d in "$root"/packages/*/src; do paths="$paths -L $d"; done
ln -s "$root/tools/check/common.el" "$tmp/lisp/nl-check-common.el" || exit 1
status=0
for impl in ${NL_IMPLS:-nelisp emacs}; do
    case $impl in nelisp) bin=${NELISP:-nelisp} ;; *) bin=${EMACS:-emacs} ;; esac
    for kind in ${NL_KINDS:-thrift-encode thrift-decode x25519 encrypt decrypt qr}; do
        start=$(date +%s)
        # shellcheck disable=SC2086
        NL_KIND=$kind "$bin" -Q --batch $paths -l "$root/tools/check/parity.el" >"$tmp/log" 2>&1
        rc=$?
        echo "$impl rc=$rc $(($(date +%s) - start))s $(grep -a 'compared' "$tmp/log" || echo 'no result')"
        if [ "$rc" -ne 0 ]; then
            status=1
            grep -aE 'differs|rror|void' "$tmp/log" | head -n 5
        fi
    done
done
echo "parity.sh: status $status"
exit $status
