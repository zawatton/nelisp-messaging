#!/bin/sh
# Make DIR a directory of pages that use public canvas libraries: the pages
# beside this script and, under DIR/lib, the libraries, fetched from the npm
# registry and checked by SHA-256.  Nothing of them is kept in the repository.
#
#   sh packages/nl-canvas-host/test/libs/fetch.sh DIR
#   NL_PROGRAMS=DIR tools/canvas-host-compare.sh
#
# Licences: Chart.js, Konva, Fabric.js, PixiJS, three.js, Phaser are MIT; p5.js is
# LGPL-2.1.
set -eu
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd -P)
dir=${1:?usage: fetch.sh DIR}
mkdir -p "$dir/lib"
cp "$here"/*.html "$dir/"
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
# name version file-in-package sha256-of-the-tarball
while read -r name version file sum; do
    tgz=$tmp/$name-$version.tgz
    curl -sfL --max-time 120 -o "$tgz" \
        "https://registry.npmjs.org/$name/-/$name-$version.tgz"
    printf '%s  %s\n' "$sum" "$tgz" | sha256sum -c - >/dev/null
    tar -xzOf "$tgz" "package/$file" >"$dir/lib/$name.js"
done <<'LIST'
chart.js 4.4.9 dist/chart.umd.js 2af62960ba6c9a8b459be41e7911a030eb68f4375ea6a3e0f513ef5dbb0f0aca
konva 9.3.20 konva.min.js cb45f4f19e434ae02257f076f43fd301f7ab2f970543a2e7af6b207377c8efe8
fabric 6.7.1 dist/index.min.js d175b13efc06e08d3791de20992f613d7b4ce959ab1203c872a7acfe595a20fd
p5 1.11.10 lib/p5.min.js 27f0eef91b77749fdb730cbbc34505d9234b1810f900c1024df828a1a98e1972
pixi.js-legacy 7.4.3 dist/pixi-legacy.min.js 83f0bbe05dcaaec2fe9b442810df7f7dddcc4f014a809f5d726c63a7ef9bda09
three 0.160.0 build/three.min.js 1ee2f935c4f555814b388e87b5ef78a44856bd2e9d0feb88643a6e193fb42856
phaser 3.88.2 dist/phaser.min.js 58f96e06b45e1949f6355f77affab3d00e621a6566609022879810ce0506937f
LIST
# three.js of today is two ES modules.
name=three version=0.188.0 tgz=$tmp/three-today.tgz
curl -sfL --max-time 120 -o "$tgz" "https://registry.npmjs.org/$name/-/$name-$version.tgz"
printf '%s  %s\n' 6a831e501974e52888e996ef7f02dd6e4d964e469717f3171249a14049d8b8d9 "$tgz" | sha256sum -c - >/dev/null
mkdir -p "$dir/lib/three-today"
for file in three.module.js three.core.js; do
    tar -xzOf "$tgz" "package/build/$file" >"$dir/lib/three-today/$file"
done
echo "fetch.sh: 8 libraries in $dir/lib"
