#!/bin/sh
# Check AES-GCM and X25519 against node:crypto, and QR matrices against
# nelisp-messenger/talk/qr.mjs (NL_QR_MJS).  NL_TAMPER=gcm|x25519|qr flips one
# result and must make it fail.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
qr=${NL_QR_MJS:-$root/../nelisp-messenger/talk/qr.mjs}
[ -f "$qr" ] || { echo "no $qr; set NL_QR_MJS" >&2; exit 1; }
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
cp "$root/tools/check/common.el" "$tmp/nl-check-common.el" || exit 1
paths="-L $tmp"
for d in "$root"/packages/*/src; do paths="$paths -L $d"; done
status=0
for impl in ${NL_IMPLS:-nelisp emacs}; do
    case $impl in nelisp) bin=${NELISP:-nelisp} ;; *) bin=${EMACS:-emacs} ;; esac
    # shellcheck disable=SC2086
    "$bin" -Q --batch $paths -l "$root/tools/check/emit.el" >"$tmp/$impl.txt" 2>"$tmp/err" \
        || { echo "$impl: emit failed"; tail -n 5 "$tmp/err"; status=1; continue; }
    if [ -n "${NL_TAMPER:-}" ]; then
        # Change the last digit of the first result of that kind.
        awk -v kind="$NL_TAMPER" '$1 == kind && !done {
            last = substr($0, length($0))
            $0 = substr($0, 1, length($0) - 1) (last == "0" ? "1" : "0")
            done = 1 } { print }' "$tmp/$impl.txt" >"$tmp/t" && mv "$tmp/t" "$tmp/$impl.txt"
    fi
    echo "$impl:"
    node "$root/tools/check/independent.mjs" "$tmp/$impl.txt" "$qr" || status=1
done
echo "independent.sh: status $status"
exit $status
