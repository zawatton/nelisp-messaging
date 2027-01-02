#!/bin/bash
# First command of a cloud session in this repository: put a prebuilt NeLisp and the two sibling checkouts that the
# checks need beside the clone, and write the variables to $NL_WORK/env.  Run again without harm.
set -euo pipefail
P=${NL_PACK:-/opt/nelisp-cloud}; W=${NL_WORK:-/tmp/nl}
[ -f "$P/tree.tar" ] || { echo "cloud-start: no runtime pack in $P"; exit 1; }
mkdir -p "$W"
if [ ! -x "$W/runtime/target/nelisp" ]; then
    mkdir -p "$W/runtime"; tar --touch -C "$W/runtime" -xf "$P/tree.tar"
    touch "$W/runtime/target/nelisp.cold" "$W/runtime/target/nelisp.cold.digest" 2>/dev/null || true
fi
mkdir -p "$W/compat"
[ -f "$W/compat/ert.el" ] || {          # the small ERT that nelisp had before it loaded GNU's
    curl -fsSL --retry 3 https://raw.githubusercontent.com/zawatton/nelisp/b3ff386225fce26fdd84c3afb012c3073c5389fd/standalone-compat/ert.el -o "$W/compat/ert.new"
    echo "db15fa1220aea9d2fb464b758babb03ecff269d434cfdeca29d9cf65bedf97f3  $W/compat/ert.new" | sha256sum -c --quiet
    mv "$W/compat/ert.new" "$W/compat/ert.el"; }
grep -q 'skip-unless' "$W/compat/ert.el" || python3 - "$W/compat/ert.el" <<'PY'
import sys
t = open(sys.argv[1]).read(); i = t.rindex("(provide 'ert)")
open(sys.argv[1], "w").write(t[:i] + """(unless (fboundp 'skip-unless)
  (defmacro skip-unless (form) `(unless ,form (ert-skip "not here"))))

""" + t[i:])
PY
# The assembler of the machine code.
[ -d "$W/nl-ndarray/packages" ] || git clone -q --depth 1 --branch lane/asm-bytes https://github.com/zawatton/nl-ndarray "$W/nl-ndarray"
[ -f "$W/nelix/nelix-builder.el" ] || git clone -q --depth 1 https://github.com/zawatton/nelix "$W/nelix"
cat > "$W/env" <<X
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs
export NELISP_NO_RUNTIME_DUMP=1  # plain start, as users have it: fewer functions than with the editor image
export NELISP=$W/runtime/target/nelisp NELISP_COMPAT=$W/compat NL_NELIX=$W/nelix NL_NDARRAY=$W/nl-ndarray/packages/nl-ndarray/src
ulimit -v 8388608
X
. "$W/env"
out=$("$NELISP" -Q --batch --eval '(princ (+ 40 2))' 2>&1 | tail -c 300)
case "$out" in *42) echo "cloud-start: ready; in every shell: . $W/env" ;; *) echo "cloud-start: runtime check failed: $out"; exit 1 ;; esac
