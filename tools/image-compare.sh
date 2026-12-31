#!/bin/sh
# Check nl-image against independent encoders and decoders.
#
#   tools/image-compare.sh compare [FORMAT...]  pixels, on both runtimes
#   tools/image-compare.sh fuzz [FORMAT...]     damaged input, on both runtimes
#
# FORMAT is jpeg, gif, webp or svg (default all).  NL_IMAGE_SEED (1) chooses
# the files; NL_TAMPER=1 damages one expectation, so compare must fail.
# NL_IMAGE_RUNTIMES ("nelisp emacs") limits the runtimes, NL_IMAGE_MUTATIONS
# (2000) the number of mutations.  Needs python3 with Pillow and numpy,
# cjpeg, cwebp, dwebp, webpmux and rsvg-convert.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
test=$root/packages/nl-image/test
nelisp=${NELISP:-nelisp}
emacs=${EMACS:-emacs}
mode=${1:-compare}
[ "$#" -gt 0 ] && shift
[ "$#" -gt 0 ] || set -- jpeg gif webp svg
runtimes=${NL_IMAGE_RUNTIMES:-nelisp emacs}
seed=${NL_IMAGE_SEED:-1}
paths="-L $root/packages/nl-image/src -L $root/packages/nl-canvas/src -L $test"
work=$(mktemp -d) || exit 1
trap 'rm -rf -- "$work"' EXIT
status=0

batch() { # runtime, then arguments
    impl=$1
    shift
    if [ "$impl" = nelisp ]; then
        # shellcheck disable=SC2086
        "$nelisp" -Q --batch $paths "$@" 2>&1 | grep -v '^Warning: NeLisp Lisp tree'
    else
        # shellcheck disable=SC2086
        "$emacs" -Q --batch $paths "$@" 2>&1
    fi
}

for format in "$@"; do
    dir=$work/$format
    mkdir -p "$dir"
    python3 "$test/compare.py" gen "$seed" "$dir" "$format" || exit 1
    ls "$dir"/*."$format" >"$work/list"
    case $mode in
        compare)
            for impl in $runtimes; do
                rm -f "$dir"/*.out
                NL_IMAGE_LIST=$work/list batch "$impl" -l "$test/nl-image-dump.el" >"$work/dump.log"
                head -n 5 "$work/dump.log" | cut -c1-200
                echo "$impl:"
                python3 "$test/compare.py" check "$dir" "$format" || status=1
            done
            ;;
        fuzz)
            total=${NL_IMAGE_MUTATIONS:-2000}
            jobs=$(nproc)
            count=$(((total + jobs - 1) / jobs))
            for impl in $runtimes; do
                i=0
                while [ "$i" -lt "$jobs" ]; do
                    NL_IMAGE_LIST=$work/list NL_IMAGE_FIRST=$((i * count)) NL_IMAGE_COUNT=$count \
                        batch "$impl" -l "$test/nl-image-fuzz.el" -f nl-image-fuzz-batch >"$work/fuzz.$i" &
                    i=$((i + 1))
                done
                wait
                cat "$work"/fuzz.* | grep -v '^fuzz:' | head -n 8 | cut -c1-200
                sum=$(cat "$work"/fuzz.* | awk -v want="$jobs" '/^fuzz:/ {p+=$2; e+=$4; n+=$6; o+=$8; k++}
                    END {printf "%d pictures, %d errors, %d internal, %d other", p, e, n, o;
                         exit (k != want || o > 0 || n > 0)}') || status=1
                echo "$impl: fuzz $format: $sum"
                rm -f "$work"/fuzz.*
            done
            ;;
        *)
            echo "unknown mode $mode" >&2
            exit 2
            ;;
    esac
done
echo "image-compare $mode: status $status"
exit $status
