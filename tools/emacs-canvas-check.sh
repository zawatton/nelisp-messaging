#!/bin/sh
# Show pictures of nl-canvas in a real Emacs on an invisible X server, take
# screenshots and compare them with the pixels nl-canvas drew, for canvas
# images (Emacs 32) and for the PNG fallback.
# NL_EMACS: the Emacs to check (default emacs).  NL_SHOTS: a directory to keep
# the screenshots in.  NL_TAMPER=1 changes the expected picture: must fail.
# Needs xvfb-run and ImageMagick's import.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
emacs=$(command -v "${NL_EMACS:-emacs}") || exit 1
command -v xvfb-run >/dev/null && command -v import >/dev/null \
    || { echo "emacs-canvas-check.sh: needs xvfb-run and import" >&2; exit 1; }
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
mkdir "$tmp/home" "$tmp/shots" || exit 1
shots=${NL_SHOTS:-$tmp/shots}
mkdir -p "$shots" || exit 1
# Never the real display.
env -u WAYLAND_DISPLAY -u DBUS_SESSION_BUS_ADDRESS GDK_BACKEND=x11 \
    HOME="$tmp/home" NL_SHOTS="$shots" \
    timeout 50 xvfb-run -a -s "-screen 0 1100x900x24" \
    "$emacs" -Q -L "$root/packages/nl-canvas/src" \
    -l "$root/tools/check/emacs-canvas.el" >"$tmp/log" 2>&1
rc=$?
grep -a '^check:' "$tmp/log" || tail -n 5 "$tmp/log"
echo "emacs-canvas-check.sh: status $rc"
exit $rc
