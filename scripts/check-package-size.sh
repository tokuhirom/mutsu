#!/usr/bin/env bash
# The five crates mutsu publishes (ADR-22524 D8, ADR-22566): mutsu-syntax,
# mutsu-core, mutsu-compiler, mutsu-prims and mutsu. crates.io refuses an
# archive over 10 MiB, and the evaluator (`mutsu`) is the one close to it, so this fails a release ahead:
#
# - when a packaged `.crate` passes 9 MiB (MUTSU_PACKAGE_LIMIT_BYTES);
# - when a crate's dependency on another of the five is not the exact
#   requirement `=<workspace version>` (D8: the lower crates are
#   implementation details, pinned exactly; the release bump changes the
#   workspace version and these pins together).
#
# `cargo package --no-verify` only lists and compresses; it builds nothing
# (about 5 s). Pass --verify to also build each crate from its packaged
# sources, which catches a file the `include` list leaves out.
#
# Usage: scripts/check-package-size.sh [--verify] [--self-test]
set -euo pipefail

limit=${MUTSU_PACKAGE_LIMIT_BYTES:-$((9 * 1024 * 1024))}
crates=(mutsu-syntax mutsu-core mutsu-compiler mutsu-prims mutsu)

# `pins <manifest> <version>`: print every dependency on one of the five whose
# requirement is not exactly `=<version>`.
pins() {
    local manifest=$1 version=$2 c
    for c in "${crates[@]}"; do
        grep -E "^${c}[[:space:]]*=" "$manifest" \
            | grep -vF "version = \"=${version}\"" \
            | sed "s|^|${manifest}: |" || true
    done
}

if [ "${1:-}" = "--self-test" ]; then
    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    printf '%s\n' 'mutsu-core = { path = "../mutsu-core", version = "=1.2.3" }' >"$tmp/ok.toml"
    printf '%s\n' 'mutsu-core = { path = "../mutsu-core", version = "1.2.3" }' >"$tmp/loose.toml"
    printf '%s\n' 'mutsu-syntax = { path = "../mutsu-syntax", version = "=1.2.2" }' >"$tmp/stale.toml"
    [ -z "$(pins "$tmp/ok.toml" 1.2.3)" ] || { echo "self-test: exact pin flagged" >&2; exit 1; }
    [ -n "$(pins "$tmp/loose.toml" 1.2.3)" ] || { echo "self-test: loose pin missed" >&2; exit 1; }
    [ -n "$(pins "$tmp/stale.toml" 1.2.3)" ] || { echo "self-test: stale pin missed" >&2; exit 1; }
    echo "check-package-size self-test: ok"
    exit 0
fi

verify=--no-verify
[ "${1:-}" = "--verify" ] && verify=

root=$(git rev-parse --show-toplevel)
cd "$root"
version=$(sed -n '/^\[workspace.package\]/,/^\[/s/^version = "\(.*\)"/\1/p' Cargo.toml)
[ -n "$version" ] || { echo "check-package-size: no [workspace.package] version" >&2; exit 1; }

bad=$(for m in Cargo.toml crates/mutsu-syntax/Cargo.toml crates/mutsu-core/Cargo.toml crates/mutsu-compiler/Cargo.toml crates/mutsu-prims/Cargo.toml; do
    pins "$m" "$version"
done)
if [ -n "$bad" ]; then
    echo "check-package-size: a dependency between the published crates is not pinned to =$version:" >&2
    echo "$bad" >&2
    exit 1
fi

args=()
for c in "${crates[@]}"; do args+=(-p "$c"); done
# shellcheck disable=SC2086
cargo package --quiet --allow-dirty $verify "${args[@]}"

status=0
for c in "${crates[@]}"; do
    file="target/package/${c}-${version}.crate"
    [ -f "$file" ] || { echo "check-package-size: $file was not written" >&2; exit 1; }
    size=$(wc -c <"$file")
    awk -v c="$c" -v s="$size" -v l="$limit" \
        'BEGIN { printf "check-package-size: %-15s %5.2f MiB (limit %.0f MiB)\n", c, s / 1048576, l / 1048576 }'
    if [ "$size" -gt "$limit" ]; then
        echo "check-package-size: $c is over the limit: move code down a crate (ADR-22524 D7) or ask crates.io for a raised limit" >&2
        status=1
    fi
done
exit $status
