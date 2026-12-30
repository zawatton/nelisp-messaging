#!/bin/sh
# Draw the same scenes with nl-canvas (through its worker) and with Chrome and
# compare the pixels and the query results.  Needs python3 and Chrome
# (NL_CHROME, else google-chrome or chromium); without Chrome: SKIPPED.
# NL_IMPL=nelisp (default) or emacs; NL_TAMPER=1 must fail; NL_LOOK=DIR
# writes side by side pictures; arguments name the scenes to run.
set -u
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
chrome=${NL_CHROME:-$(command -v google-chrome || command -v chromium || command -v chromium-browser)}
if [ -z "$chrome" ] || ! command -v "$chrome" >/dev/null 2>&1; then
    echo "chrome-canvas-check.sh: SKIPPED (no Chrome; set NL_CHROME)"
    exit 0
fi
exec python3 -I -B "$root/tools/check/chrome_canvas.py" "$root" "$chrome" "$@"
