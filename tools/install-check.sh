#!/bin/sh
# Make the recipes, install them into a scratch nelix profile, load the
# installed files on both runtimes, and check that a changed tarball is
# refused.  NL_NELIX: nelix checkout.  Everything is removed afterwards.
set -u
ulimit -v 8388608 || exit 1
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd -P) || exit 1
nelix=${NL_NELIX:-$root/../nelix}
nelisp=${NELISP:-nelisp}
emacs=$(command -v "${EMACS:-emacs}") || exit 1
nelisp=$(command -v "$nelisp") || exit 1
[ -f "$nelix/nelix-builder.el" ] || { echo "no nelix in $nelix; set NL_NELIX" >&2; exit 1; }
names="nl-thrift nl-crypto nl-qr nl-mime nl-maildir nl-schedule nl-outbox nl-canvas nl-js nl-image nl-jsregexp nl-glsl nl-webgl nl-webgl-js nl-canvas-host nl-canvas-window nl-canvas-chart nl-canvas-3d nl-canvas-native nl-canvas-view"
tmp=$(mktemp -d) || exit 1
trap 'rm -rf -- "$tmp"' EXIT
status=0

install() { # SCRATCH TREE LOG
    mkdir -p "$1/home" || return 1
    # A private HOME keeps every nelix default inside the scratch directory.
    # shellcheck disable=SC2086
    env HOME="$1/home" XDG_CACHE_HOME="$1/home/cache" XDG_DATA_HOME="$1/home/data" \
        XDG_STATE_HOME="$1/home/state" XDG_CONFIG_HOME="$1/home/config" \
        NL_SCRATCH="$1" NL_REGISTRY_ROOT="$2" \
        "$emacs" -Q --batch -L "$nelix" -l "$root/tools/check/install.el" $names >"$3" 2>&1
}

mkdir "$tmp/tree" || exit 1
# Work on a copy, so that neither the recipes nor dist/ of the tree change.
cp -R "$root/packages" "$root/tools" "$tmp/tree/" || exit 1
"$tmp/tree/tools/make-recipe" >"$tmp/recipes" || exit 1
if [ -d "$root/registry" ]; then
    diff -r "$root/registry" "$tmp/tree/registry" >/dev/null \
        && echo "committed recipes match the sources" \
        || { echo "registry/ is stale: run tools/make-recipe"; status=1; }
fi

if install "$tmp/ok" "$tmp/tree" "$tmp/log"; then
    paths=
    for n in $names; do
        dir=$(sed -n "s/^installed $n //p" "$tmp/log")
        [ -n "$dir" ] && paths="$paths -L $dir/src"
    done
    for impl in "$nelisp" "$emacs"; do
        # shellcheck disable=SC2086
        out=$(cd "$tmp" && NL_SCRATCH="$tmp/ok/store" "$impl" -Q --batch $paths \
                  -l "$root/tools/check/installed.el" 2>&1)
        rc=$?
        echo "$(basename "$impl"): rc=$rc $(printf '%s' "$out" | tail -n 3)"
        [ "$rc" -eq 0 ] || status=1
    done
else
    echo "install failed"; grep -av '^$' "$tmp/log" | tail -n 8; status=1
fi

# One byte more in a tarball must stop the install.
changed=$(sed -n 's|.*"file://dist/\([^"]*\)".*|\1|p' "$tmp/tree/registry/packages/nelisp/nl-thrift.el" | head -n 1)
[ -n "$changed" ] && [ -f "$tmp/tree/dist/$changed" ] || { echo "no tarball of nl-thrift to change"; exit 1; }
printf x >>"$tmp/tree/dist/$changed"
if install "$tmp/bad" "$tmp/tree" "$tmp/badlog"; then
    echo "changed tarball was installed"; status=1
elif grep -aq 'hash mismatch' "$tmp/badlog"; then
    echo "changed tarball refused: hash mismatch"
else
    echo "changed tarball: unexpected failure"; tail -n 5 "$tmp/badlog"; status=1
fi
echo "install-check.sh: status $status"
exit $status
