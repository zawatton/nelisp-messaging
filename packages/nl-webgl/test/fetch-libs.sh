#!/bin/sh
# fetch-libs.sh DIR: download the public libraries that the programs of
# lib-apps/ use into DIR.  They are not kept in the repository.  Each archive
# is pinned by version and SHA-256.  Licences: gl-matrix and TWGL are MIT.
set -eu
dir=$1
mkdir -p "$dir"
fetch() { # PACKAGE VERSION SHA256
    curl -sSfL -o "$dir/$1.tgz" "https://registry.npmjs.org/$1/-/$1-$2.tgz"
    echo "$3  $dir/$1.tgz" | sha256sum -c - >/dev/null
    mkdir -p "$dir/$1"
    tar -xzf "$dir/$1.tgz" -C "$dir/$1"
}
fetch gl-matrix 3.4.3 b1ec4d97dc97f9884f5f017b7f9c3555884b4d3191534cdc59b7ede27dc4ea75
fetch twgl.js 5.5.4 5afba0ff776723943cb3fd02fea74f11323af3b50cd9fabcd90ecc36db5695c7
