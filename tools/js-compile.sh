#!/bin/sh
# Write the byte-compiled engine of nl-js for a NeLisp into its cache.  The
# NeLisp compiles it if it has a byte compiler; else GNU Emacs does.
# env: NELISP, EMACS, NL_JS_CACHE (default $XDG_CACHE_HOME/nl-js).
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P)
src=$root/packages/nl-js/src
nelisp=${NELISP:-nelisp}
q() { "$nelisp" -Q --batch -L "$src" --eval "$1" 2>/dev/null | tail -n 1; }
key=$(q "(progn (require 'nl-js-cache) (princ (nl-js-cache-key)) (terpri))")
[ "${#key}" -eq 64 ] || { echo "js-compile: no key from $nelisp" >&2; exit 1; }
if [ "$(q "(progn (princ (if (require 'bytecomp nil t) 1 0)) (terpri))")" = 1 ]; then
    timeout 600 "$nelisp" -Q --batch -L "$src" -L "$root/packages/nl-jsregexp/src" \
        --eval "(progn (require 'nl-js-cache) (princ (nl-js-compile-cache)) (terpri))"
else
    timeout 600 "${EMACS:-emacs}" -Q --batch -L "$src" -L "$root/packages/nl-jsregexp/src" \
        --eval "(progn (require 'nl-js-cache) (princ (nl-js-compile-cache \"$key\")) (terpri))"
fi
