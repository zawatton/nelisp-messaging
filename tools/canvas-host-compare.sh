#!/bin/sh
# Draw the programs of packages/nl-canvas-host/test/programs with nl-canvas-host
# and in Chromium (playwright; fixed clock and seeded Math.random in both) and
# compare the frames.  Needs node, playwright and the DejaVu fonts (NL_FONT);
# without node or playwright: SKIPPED.  NL_IMPL=emacs (default) or nelisp;
# NL_TAMPER=1 must fail; NL_LOOK=DIR keeps the pictures; arguments name the
# programs to run.  NL_GPU=1 draws WebGL with nl-webgl-gpu: NL_GPU_LISP is the
# lisp directory of nelisp-gpu, NL_GPU_SERVER its server program.
# NL_NDARRAY, the source directory of nl-ndarray, adds nl-canvas-native.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
if ! command -v node >/dev/null 2>&1; then
    echo "canvas-host-compare.sh: SKIPPED (no node)"
    exit 0
fi
NODE_PATH=${NODE_PATH:-$(npm root -g 2>/dev/null)}
export NODE_PATH
if ! node -e 'require("playwright")' >/dev/null 2>&1; then
    echo "canvas-host-compare.sh: SKIPPED (no playwright)"
    exit 0
fi
exec node "$root/packages/nl-canvas-host/test/compare/compare.cjs" "$root" "$@"
