#!/bin/sh
# Compare what nl-glsl accepts and refuses with glslangValidator, on the
# shaders of packages/nl-glsl/test/shaders.txt.  Each case states what is
# expected; both compilers must agree with it.  RUNTIME=nelisp runs nl-glsl
# on NeLisp.  A negative control checks that a wrong verdict is noticed.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
pkg=$root/packages/nl-glsl
command -v glslangValidator >/dev/null || { echo "no glslangValidator (package glslang-tools)" >&2; exit 1; }
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT

# One file per case and stage: NNN.EXPECT.vert / NNN.EXPECT.frag.
awk -v dir="$tmp" '
function flush() {
    if (kind == "") return
    n++
    id = sprintf("%03d.%s.%s", n, expect, name)
    if (kind == "link") {
        emit(dir "/" id ".link.vert", "vert", first)
        emit(dir "/" id ".link.frag", "frag", body)
    } else emit(dir "/" id "." kind, kind, body)
    kind = ""
}
function emit(file, stage, text) {
    if (stage == "frag" && name !~ /^raw/ && text !~ /precision /)
        text = "precision mediump float;\n" text
    printf "%s", text > file
    close(file)
}
/^=== / { flush(); expect = $2; kind = $3; name = $4; body = ""; first = ""; next }
/^---$/ { first = body; body = ""; next }
{ body = body $0 "\n" }
END { flush() }
' "$pkg/test/shaders.txt" || exit 1

# glslang: file verdict line
(
    cd "$tmp" || exit 1
    for f in *.vert *.frag; do
        case $f in
            *.link.frag) continue ;;
            *.link.vert)
                g=${f%.vert}.frag
                out=$(glslangValidator -l "$f" "$g" 2>&1) && v=ok || v=bad
                echo "${f%.vert} $v 0" ;;
            *)
                out=$(glslangValidator -l "$f" 2>&1) && v=ok || v=bad
                out=$(glslangValidator "$f" 2>&1)
                line=$(printf '%s\n' "$out" | sed -n 's/^ERROR: 0:\([0-9]*\):.*/\1/p' | head -n 1)
                echo "$f $v ${line:-0}" ;;
        esac
    done
) | sort >"$tmp/glslang.out"

if [ "${RUNTIME:-emacs}" = nelisp ]; then
    impl=${NELISP:-nelisp}
    extra="-L ${NELISP_COMPAT:?set NELISP_COMPAT}"
else
    impl=${EMACS:-emacs}
    extra=
fi
# shellcheck disable=SC2086
"$impl" -Q --batch -L "$pkg/src" $extra -l "$pkg/test/nl-glsl-verdicts.el" "$tmp" \
    2>"$tmp/impl.err" | grep -E '^[0-9]' | sort >"$tmp/ours.out"
[ -s "$tmp/ours.out" ] || { echo "nl-glsl gave no verdicts"; tail -n 5 "$tmp/impl.err"; exit 1; }

compare() { # OURS: print one line per disagreement
    join "$tmp/glslang.out" "$1" | awk '{
        split($1, p, "."); want = p[2]
        if ($2 != want || $4 != want)
            printf "%s expected=%s glslang=%s nl-glsl=%s\n", $1, want, $2, $4
    }'
}

compare "$tmp/ours.out" >"$tmp/diff"
total=$(grep -c . "$tmp/glslang.out")
joined=$(join "$tmp/glslang.out" "$tmp/ours.out" | grep -c .)
differ=$(grep -c . "$tmp/diff")
lines=$(join "$tmp/glslang.out" "$tmp/ours.out" |
    awk '$2 == "bad" && $4 == "bad" && $3 > 0 && $5 > 0 { n++; if ($3 == $5) s++ }
         END { printf "%d of %d", s, n }')
head -n 40 "$tmp/diff"
echo "cases: $total, judged by both: $joined, disagreements: $differ, same error line: $lines"

# Negative control: flipping one of our verdicts must be noticed.
awk 'NR == 1 { $2 = ($2 == "ok" ? "bad" : "ok") } { print }' "$tmp/ours.out" >"$tmp/mutated"
if [ "$(compare "$tmp/mutated" | grep -c .)" -le "$differ" ] && ! grep -q "^$(head -n 1 "$tmp/ours.out" | cut -d' ' -f1) " "$tmp/diff"; then
    echo "negative control: FAILED to notice a wrong verdict"
    exit 1
fi
echo "negative control: a flipped verdict is noticed"
[ "$differ" -eq 0 ] && [ "$total" -eq "$joined" ] && [ "$total" -ge 150 ]
