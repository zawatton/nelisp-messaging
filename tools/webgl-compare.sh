#!/bin/sh
# Compare nl-webgl with a browser: the scenes of packages/nl-webgl/test are
# drawn by Chromium (SwiftShader, through playwright) and by the Lisp
# rasterizer, pixel by pixel.  Then a tampered Lisp run must fail.
# NL_LISP: the Lisp to draw with (default $EMACS or emacs; $NELISP works too).
# NL_GPU=1 draws with nl-webgl-gpu; NL_GPU_LISP is the lisp directory of
# nelisp-gpu.
# NL_CHROME_GPU=1 lets Chrome draw the programs on the GPU as well (default
# with NL_GPU=1; 0 uses SwiftShader).
# NL_LOOK=DIR keeps the outputs.  Node must find playwright (NODE_PATH).
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
pkg=$root/packages/nl-webgl
lisp=${NL_LISP:-${EMACS:-emacs}}
node=${NODE:-node}
if ! "$node" -e 'require("playwright")' 2>/dev/null; then
    NODE_PATH=$(npm root -g 2>/dev/null)
    export NODE_PATH
    "$node" -e 'require("playwright")' || { echo "webgl-compare: no playwright for node" >&2; exit 2; }
fi
tmp=${NL_LOOK:-$(mktemp -d)} || exit 1
[ -n "${NL_LOOK:-}" ] || trap 'rm -rf -- "$tmp"' EXIT
mkdir -p "$tmp/real" "$tmp/tampered"
gpu=
if [ "${NL_GPU:-}" = 1 ]; then
    # The same GPU on both sides: SwiftShader takes its samples elsewhere.
    NL_CHROME_GPU=${NL_CHROME_GPU:-1}
    export NL_GPU NL_CHROME_GPU
    gpu="-L $root/packages/nl-glsl/src -L $root/packages/nl-webgl-gpu/src -L ${NL_GPU_LISP:?}"
fi

render() { # DIRECTORY TAMPER
    ( ulimit -v 8388608
      NL_SCENES=$pkg/test/webgl-scenes.sexp NL_OUT=$1 NL_TAMPER=$2 \
          "$lisp" -Q --batch -L "$pkg/src" $gpu -l "$pkg/test/webgl-compare.el"
          )
}

render "$tmp/real" 0 || exit 1
render "$tmp/tampered" 1 || exit 1
status=0
"$node" "$pkg/test/webgl-compare.js" "$pkg/test/webgl-scenes.sexp" "$tmp/real" || status=1
if "$node" "$pkg/test/webgl-compare.js" "$pkg/test/webgl-scenes.sexp" "$tmp/tampered" >"$tmp/tampered.log"; then
    echo "FAIL negative control: a tampered rendering passed"
    status=1
else
    echo "ok   negative control: tampered rendering fails ($(tail -n 1 "$tmp/tampered.log"))"
fi

# The programs of test/apps: the same JavaScript in Chromium and in nl-js.
mkdir -p "$tmp/apps"
"$node" "$pkg/test/webgl-apps.js" "$pkg/test/apps" "$tmp/apps" 64 || exit 1
packages=$(dirname "$pkg")
( ulimit -v 8388608
  "$lisp" -Q --batch -L "$pkg/src" -L "$packages/nl-glsl/src" -L "$packages/nl-js/src" \
      -L "$packages/nl-jsregexp/src" \
      -L "$packages/nl-canvas/src" -L "$packages/nl-image/src" $gpu -l "$pkg/test/webgl-apps.el" \
      --eval "(nla-main \"$pkg/test/apps\" \"$tmp/apps\" 64)" ) || status=1

# The programs of test/apps2 use WebGL 2, which only the CPU rasterizer draws.
# A second run with red and blue exchanged must fail.
if [ "${NL_GPU:-}" != 1 ]; then
    mkdir -p "$tmp/apps2"
    "$node" "$pkg/test/webgl-apps.js" "$pkg/test/apps2" "$tmp/apps2" 64 || exit 1
    render2() { # TAMPER
        ( ulimit -v 8388608
          NL_TAMPER=$1 "$lisp" -Q --batch -L "$pkg/src" -L "$packages/nl-glsl/src" \
              -L "$packages/nl-js/src" -L "$packages/nl-jsregexp/src" \
              -L "$packages/nl-canvas/src" -L "$packages/nl-image/src" \
              -l "$pkg/test/webgl-apps.el" \
              --eval "(nla-main \"$pkg/test/apps2\" \"$tmp/apps2\" 64)" )
    }
    render2 0 || status=1
    if render2 channel >"$tmp/tampered2.log"; then
        echo "FAIL negative control: a tampered WebGL 2 rendering passed"
        status=1
    else
        echo "ok   negative control: tampered WebGL 2 rendering fails ($(tail -n 1 "$tmp/tampered2.log"))"
    fi
fi

# The programs of test/lib-apps use public libraries, downloaded to NL_LIBS.
if [ -n "${NL_LIBS:-}" ]; then
    mkdir -p "$tmp/lib-apps"
    [ -f "$NL_LIBS/twgl.js.tgz" ] || "$pkg/test/fetch-libs.sh" "$NL_LIBS" || exit 1
    "$node" "$pkg/test/webgl-apps.js" "$pkg/test/lib-apps" "$tmp/lib-apps" 64 "$NL_LIBS" "$pkg/test/apps" || exit 1
    ( ulimit -v 8388608
      "$lisp" -Q --batch -L "$pkg/src" -L "$packages/nl-glsl/src" -L "$packages/nl-js/src" \
          -L "$packages/nl-jsregexp/src" -L "$packages/nl-canvas/src" -L "$packages/nl-image/src" \
          $gpu -l "$pkg/test/webgl-apps.el" \
          --eval "(nla-main \"$pkg/test/lib-apps\" \"$tmp/lib-apps\" 64 nil \"$NL_LIBS\" \"$pkg/test/apps\")" ) || status=1
else
    echo "skip programs with public libraries: set NL_LIBS to a directory to run them"
fi
exit $status
