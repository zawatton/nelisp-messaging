#!/bin/sh
# Run the official test262 suite against nl-js.
#
#   tools/test262.sh [directory-under-test/ ...]
#
# The suite is fetched at a pinned commit into NL_T262_DIR (default a
# directory under TMPDIR), never into this repository.  Files are run in
# chunks, at most four processes, each command under a minute.  A ledger with
# pass counts per directory is written to NL_T262_LEDGER (default
# packages/nl-js/test262-ledger.txt).  NL_T262_STRIDE=N runs every Nth file.
# The engine is run on GNU Emacs, byte-compiled; NL_T262_BIN overrides it.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
pin=${NL_T262_COMMIT:-3bdf15a6e251c469fea90cc613486b84272785a7}
suite=${NL_T262_DIR:-${TMPDIR:-/tmp}/nl-js-test262-$pin}
bin=${NL_T262_BIN:-${EMACS:-emacs}}
stride=${NL_T262_STRIDE:-1}
ledger=${NL_T262_LEDGER:-$root/packages/nl-js/test262-ledger.txt}

if [ ! -f "$suite/harness/assert.js" ]; then
    mkdir -p "$suite" &&
    git -C "$suite" init -q &&
    git -C "$suite" fetch -q --depth 1 https://github.com/tc39/test262 "$pin" &&
    git -C "$suite" checkout -q FETCH_HEAD || { echo "test262.sh: cannot fetch $pin" >&2; exit 1; }
fi

work=$(mktemp -d) || exit 1
trap 'rm -rf -- "$work"' EXIT
mkdir "$work/el" "$work/chunks" "$work/out"
cp "$root"/packages/nl-js/src/*.el "$work/el/"
[ -d "$root/packages/nl-jsregexp/src" ] && cp "$root"/packages/nl-jsregexp/src/*.el "$work/el/"
"$bin" -Q --batch -L "$work/el" -f batch-byte-compile "$work"/el/*.el >"$work/compile.log" 2>&1

[ "$#" -gt 0 ] || set -- language built-ins/Array built-ins/ArrayBuffer built-ins/ArrayIteratorPrototype \
    built-ins/AsyncFunction built-ins/AsyncGeneratorPrototype built-ins/AsyncIteratorPrototype built-ins/Boolean \
    built-ins/DataView built-ins/Date built-ins/Error built-ins/Function built-ins/GeneratorFunction \
    built-ins/GeneratorPrototype built-ins/Infinity built-ins/JSON built-ins/Map built-ins/MapIteratorPrototype \
    built-ins/Math built-ins/NaN built-ins/NativeErrors built-ins/Number built-ins/Object built-ins/Promise \
    built-ins/RegExp built-ins/Set built-ins/SetIteratorPrototype built-ins/String built-ins/StringIteratorPrototype \
    built-ins/Symbol built-ins/TypedArray built-ins/TypedArrayConstructors built-ins/WeakMap built-ins/WeakSet \
    built-ins/decodeURI built-ins/global built-ins/isFinite built-ins/isNaN built-ins/parseFloat \
    built-ins/parseInt built-ins/undefined
for d in "$@"; do
    (cd "$suite" && find "test/$d" -name '*.js' ! -name '*_FIXTURE.js' 2>/dev/null)
done | LC_ALL=C sort | awk -v n="$stride" '(NR-1)%n==0' >"$work/files"
split -l "${NL_T262_CHUNK:-150}" "$work/files" "$work/chunks/c"

cat >"$work/chunk.sh" <<'CHUNK'
# Run one chunk; after a crash or timeout, blame the next file and go on.
suite=$1; bin=$2; work=$3; root=$4; list=$5
out=$work/out/$(basename "$list")
: >"$out"
cp "$list" "$out.todo"
while [ -s "$out.todo" ]; do
    before=$(wc -l <"$out")
    timeout 55 "$bin" -Q --batch -L "$work/el" -l "$root/tools/check/test262.el" "$suite" "$out.todo" "$out" >/dev/null 2>&1
    rc=$?
    done_now=$(($(wc -l <"$out") - before))
    total=$(wc -l <"$out.todo")
    [ "$done_now" -ge "$total" ] && break
    # A timeout with progress is only a long chunk; otherwise blame one file.
    if [ "$rc" -ne 124 ] || [ "$done_now" -eq 0 ]; then
        echo "F $(sed -n "$((done_now + 1))p" "$out.todo") crash-or-timeout rc=$rc" >>"$out"
        done_now=$((done_now + 1))
    fi
    tail -n +$((done_now + 1)) "$out.todo" >"$out.next"
    mv "$out.next" "$out.todo"
done
rm -f "$out.todo"
CHUNK
ls "$work"/chunks/* | xargs -P 4 -I{} sh "$work/chunk.sh" "$suite" "$bin" "$work" "$root" {}

cat "$work"/out/* >"$work/all"
[ -n "${NL_T262_RESULTS:-}" ] && cp "$work/all" "$NL_T262_RESULTS"
{
    echo "# test262 $pin, stride $stride, $(wc -l <"$work/files") files"
    echo "# columns: passed failed skipped directory"
    awk '{ split($2, p, "/"); d = p[2] "/" p[3]; k[d] = 1; n[$1 " " d]++; t[$1]++ }
         END { for (d in k) printf "%d %d %d %s\n", n["P " d], n["F " d], n["S " d], d
               printf "%d %d %d TOTAL\n", t["P"], t["F"], t["S"] }' "$work/all" | LC_ALL=C sort -k4
    echo "# skipped by feature or kind: count name"
    awk '$1 == "S" { c[$3]++ } END { for (f in c) print "#", c[f], f }' "$work/all" | LC_ALL=C sort -k2 -rn
} >"$ledger"
grep ' TOTAL$' "$ledger"
