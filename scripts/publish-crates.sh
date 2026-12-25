#!/usr/bin/env bash
# Publish the four library crates to crates.io in dependency order
# (ADR-22524 D8): mutsu-syntax, mutsu-core, mutsu-compiler, mutsu.
#
# release.yml's `crates` job runs it on every `v*` tag, next to the npm
# publish, so the library and the binaries ship the same version together. It
# runs only on the commit the tag `v<version>` points at and refuses anything
# else. cargo reads the token from CARGO_REGISTRY_TOKEN (the `release`
# environment's secret); this script never takes one as an argument.
#
# The archives are made from the copy `stage-packages.py` writes: `mutsu` ships
# without its `//` comments, which keeps it under the crates.io size limit.
#
# --dry-run packages and verifies each crate (builds it from its packaged
# sources) without uploading. A crate whose version is already on crates.io
# is skipped, so a run that stopped half-way can be repeated.
#
# Usage: scripts/publish-crates.sh [--dry-run]
set -euo pipefail

dry=
[ "${1:-}" = "--dry-run" ] && dry=--dry-run

root=$(git rev-parse --show-toplevel)
cd "$root"
version=$(sed -n '/^\[workspace.package\]/,/^\[/s/^version = "\(.*\)"/\1/p' Cargo.toml)
[ -n "$version" ] || { echo "publish-crates: no [workspace.package] version" >&2; exit 1; }

if [ -z "$dry" ]; then
    # In release.yml the checkout is the pushed tag itself.
    if [ "${GITHUB_REF_TYPE:-}" = tag ] && [ "${GITHUB_REF_NAME:-}" = "v${version}" ]; then
        tag_commit=$(git rev-parse HEAD)
    else
        tag_commit=$(git rev-parse -q --verify "refs/tags/v${version}^{commit}" || true)
    fi
    if [ "$tag_commit" != "$(git rev-parse HEAD)" ]; then
        echo "publish-crates: HEAD is not the commit tagged v${version}" >&2
        exit 1
    fi
    if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
        echo "publish-crates: the working tree has changes" >&2
        exit 1
    fi
    if [ -z "${CARGO_REGISTRY_TOKEN:-}" ]; then
        echo "publish-crates: CARGO_REGISTRY_TOKEN is not set" >&2
        exit 1
    fi
fi

scripts/check-package-size.sh

# The build of each archive still goes to this checkout's target directory.
CARGO_TARGET_DIR=$(cargo metadata --format-version 1 --no-deps \
    | python3 -c 'import json, sys; print(json.load(sys.stdin)["target_directory"])')
export CARGO_TARGET_DIR
staged=$(mktemp -d)
trap 'rm -rf "$staged"' EXIT
scripts/stage-packages.py "$staged"
cd "$staged"

# Whether crates.io already has `<crate>` at `<version>`.
published() {
    local name=$1 v=$2
    curl -fsS -A "mutsu-release-script" "https://crates.io/api/v1/crates/${name}/${v}" >/dev/null 2>&1
}

if [ -n "$dry" ]; then
    # One invocation: cargo packages the workspace members together, so a
    # crate's dependencies resolve to the sibling archives, not crates.io.
    cargo publish --dry-run -p mutsu-syntax -p mutsu-core -p mutsu-compiler -p mutsu
    exit 0
fi

# One at a time, lowest first: cargo waits until each upload is in the index
# before the next crate resolves it.
for c in mutsu-syntax mutsu-core mutsu-compiler mutsu; do
    if published "$c" "$version"; then
        echo "publish-crates: $c $version is already on crates.io; skipped"
        continue
    fi
    cargo publish -p "$c"
done
