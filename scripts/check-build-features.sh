#!/usr/bin/env bash
# `cargo build` and `cargo test` must resolve every dependency they share to
# the same features. Cargo unifies features per command, so one dev-dependency
# that asks for more features of a shared crate gives the two commands two
# builds of that crate and of everything above it: `cargo build` straight
# after `cargo test` then recompiled the whole interpreter (187 s against
# 0.3 s, #23780).
#
# Fix a finding by naming the library's feature list in the dev-dependency
# (`default-features = false, features = [...]`).
#
# Usage: scripts/check-build-features.sh [--self-test]
set -euo pipefail

cd "$(dirname "$0")/.."

# The lines of the first list that are missing from the second: a package
# whose features change when dev-dependencies are part of the build.
changed() {
    comm -23 "$1" "$2"
}

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

if [ "${1:-}" = "--self-test" ]; then
    printf '%s\n' 'a v1 [std]' 'b v1 []' >"$tmp/build"
    printf '%s\n' 'a v1 [std]' 'b v1 []' 'only-tests v1 []' >"$tmp/same"
    printf '%s\n' 'a v1 [default,std]' 'b v1 []' >"$tmp/more"
    [ -z "$(changed "$tmp/build" "$tmp/same")" ] || { echo "self-test: equal features flagged" >&2; exit 1; }
    [ "$(changed "$tmp/build" "$tmp/more")" = 'a v1 [std]' ] || { echo "self-test: extra feature missed" >&2; exit 1; }
    echo "check-build-features self-test: ok"
    exit 0
fi

# One line per package with its features, for the given dependency kinds.
resolved() {
    cargo tree --locked --workspace -e "$1" --prefix none -f '{p} [{f}]' \
        | sed 's/ (\*)$//' | LC_ALL=C sort -u
}

resolved normal,build >"$tmp/build"
resolved normal,build,dev >"$tmp/test"
bad=$(LC_ALL=C changed "$tmp/build" "$tmp/test")
if [ -n "$bad" ]; then
    echo "These packages get other features when tests are built, so cargo build and cargo test recompile each other's work:" >&2
    echo "$bad" >&2
    echo "Give the dev-dependency that causes it the library's feature list (see scripts/check-build-features.sh)." >&2
    exit 1
fi
echo "check-build-features: ok"
