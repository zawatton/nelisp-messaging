#!/bin/sh
# Draw the 13 canvas scenes and the demo on the CPU and on the GPU and compare
# every pixel.  NL_GPU_LISP and NL_GPU_SERVER name the nelisp-gpu libraries and
# server program; NL_IMPL=nelisp (default) or emacs; NL_TAMPER=1 must fail.
# NL_CASES="0 1 ..." limits the run.  Without a usable GPU: SKIPPED.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
impl=${NL_IMPL:-nelisp}
if [ "$impl" = emacs ]; then lisp=${EMACS:-emacs}; else lisp=${NELISP:-nelisp}; fi
gpu=${NL_GPU_LISP:-$root/../nelisp-gpu/lisp}
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
python3 -B -c '
import sys, json, importlib.util
spec = importlib.util.spec_from_file_location("s", sys.argv[1])
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)
for i, s in enumerate(m.scenes(sys.argv[2])):
    r = {k: s[k] for k in ("width", "height", "background", "commands") if k in s}
    r.update(id=i, output=sys.argv[2] + "/o%d.png" % i)
    print(json.dumps(r))
' "$root/tools/check/chrome_scenes.py" "$tmp" > "$tmp/scenes" || exit 1
NL_CANVAS_OUT=$tmp/demo.png NL_SCENES=$tmp/scenes "$lisp" -Q --batch -L "$root/packages/nl-canvas/src" \
    -L "$root/packages/nl-canvas-gpu/src" -L "$gpu" \
    ${NL_COMPAT_PATH:+-L "$NL_COMPAT_PATH"} -l "$root/tools/check/canvas-gpu.el" -l "$root/packages/nl-canvas/examples/demo.el" \
    -f nl-canvas-gpu-check
