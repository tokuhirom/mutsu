#!/usr/bin/env bash
# The four crates mutsu publishes (ADR-22524 D8): mutsu-syntax, mutsu-core,
# mutsu-compiler and mutsu. crates.io refuses an archive over 10 MiB, and the
# evaluator (`mutsu`) is the one close to it, so this fails a release ahead:
#
# - when a packaged `.crate` passes 9 MiB (MUTSU_PACKAGE_LIMIT_BYTES);
# - when a crate's dependency on another of the four is not the exact
#   requirement `=<workspace version>` (D8: the lower crates are
#   implementation details, pinned exactly; the release bump changes the
#   workspace version and these pins together);
# - when the `include` list of `mutsu` leaves out a source that is not declared
#   under `#[cfg(test)]`: the published crate would not build, and only a
#   release packages with verification.
#
# The archives are made from the copy `stage-packages.py` writes, as
# `publish-crates.sh` makes them: `mutsu` ships without its `//` comments.
#
# `cargo package --no-verify` only lists and compresses; it builds nothing
# (about 5 s). Pass --verify to also build each crate from its packaged
# sources, which catches a file the `include` list leaves out.
#
# Usage: scripts/check-package-size.sh [--verify] [--self-test]
set -euo pipefail

limit=${MUTSU_PACKAGE_LIMIT_BYTES:-$((9 * 1024 * 1024))}
crates=(mutsu-syntax mutsu-core mutsu-compiler mutsu)

# `pins <manifest> <version>`: print every dependency on one of the four whose
# requirement is not exactly `=<version>`.
pins() {
    local manifest=$1 version=$2 c
    for c in "${crates[@]}"; do
        grep -E "^${c}[[:space:]]*=" "$manifest" \
            | grep -vF "version = \"=${version}\"" \
            | sed "s|^|${manifest}: |" || true
    done
}

# `untested <source file>...`: print each file that is not a module declared
# under `#[cfg(test)]`, nor below one that is.
untested() {
    python3 - "$@" <<'PY'
import re
import sys
from pathlib import Path

DECL = re.compile(
    r'((?:^[ \t]*#\[[^\n]*\]\n)*)^[ \t]*(?:pub(?:\([a-z]+\))? )?mod (\w+);', re.M
)


def declared(path):
    """The attributes of the `mod` item that loads `path`, or None."""
    stem = path.parent.name if path.name == "mod.rs" else path.stem
    home = path.parent.parent if path.name == "mod.rs" else path.parent
    # The file may be declared by its directory's module or, with `#[path]`,
    # by one further up.
    for folder in (home, *home.parents):
        for source in sorted(folder.glob("*.rs")):
            for attrs, name in DECL.findall(source.read_text(encoding="utf-8")):
                by_path = re.search(r'#\[path = "([^"]+)"\]', attrs)
                if by_path:
                    if (source.parent / by_path[1]).resolve() == path.resolve():
                        return attrs
                elif name == stem and (folder == home or source.stem in home.parts):
                    # The second form is `a.rs` declaring `a/x.rs`, or, from
                    # an inline `mod b`, `a/b/x.rs`.
                    return attrs
        if folder.name == "src":
            break
    return None


def test_only(path):
    attrs = declared(path)
    if attrs is not None and "#[cfg(test)]" in attrs:
        return True
    # A file below a test-only module is test-only with it.
    above = path.parent / "mod.rs"
    return path.name != "mod.rs" and above.exists() and test_only(above)


for name in sys.argv[1:]:
    if not test_only(Path(name)):
        print(name)
PY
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
    mkdir -p "$tmp/src/a/tests"
    printf '%s\n' '#[cfg(test)]' '#[path = "a_tests.rs"]' 'mod tests;' 'mod b_tests;' 'mod a;' >"$tmp/src/lib.rs"
    printf '%s\n' '#[cfg(test)]' 'mod tests;' >"$tmp/src/a/mod.rs"
    printf '%s\n' 'mod part;' >"$tmp/src/a/tests/mod.rs"
    touch "$tmp/src/a_tests.rs" "$tmp/src/b_tests.rs" "$tmp/src/a/tests/part.rs"
    [ -z "$(untested "$tmp/src/a_tests.rs" "$tmp/src/a/tests/mod.rs" "$tmp/src/a/tests/part.rs")" ] \
        || { echo "self-test: test-only source flagged" >&2; exit 1; }
    [ "$(untested "$tmp/src/b_tests.rs")" = "$tmp/src/b_tests.rs" ] \
        || { echo "self-test: excluded library source missed" >&2; exit 1; }
    echo "check-package-size self-test: ok"
    exit 0
fi

verify=--no-verify
[ "${1:-}" = "--verify" ] && verify=

root=$(git rev-parse --show-toplevel)
cd "$root"
version=$(sed -n '/^\[workspace.package\]/,/^\[/s/^version = "\(.*\)"/\1/p' Cargo.toml)
[ -n "$version" ] || { echo "check-package-size: no [workspace.package] version" >&2; exit 1; }

bad=$(for m in Cargo.toml crates/mutsu-syntax/Cargo.toml crates/mutsu-core/Cargo.toml crates/mutsu-compiler/Cargo.toml; do
    pins "$m" "$version"
done)
if [ -n "$bad" ]; then
    echo "check-package-size: a dependency between the published crates is not pinned to =$version:" >&2
    echo "$bad" >&2
    exit 1
fi

# Sources the archive leaves out. `git ls-files` also lists a file deleted but
# not yet committed, hence the existence test.
listed=$(cargo package --list --allow-dirty -p mutsu | LC_ALL=C sort)
mapfile -t left_out < <(comm -13 <(printf '%s\n' "$listed") \
    <(git ls-files --cached --others --exclude-standard -- 'src/*.rs' | LC_ALL=C sort -u) \
    | while read -r f; do if [ -f "$f" ]; then echo "$f"; fi; done)
if [ ${#left_out[@]} -gt 0 ]; then
    bad=$(untested "${left_out[@]}")
    if [ -n "$bad" ]; then
        echo "check-package-size: \`include\` in Cargo.toml leaves out sources that are not under #[cfg(test)]:" >&2
        echo "$bad" >&2
        exit 1
    fi
fi

# Not always `target/`: CARGO_TARGET_DIR and `build.target-dir` move it.
packages=$(cargo metadata --format-version 1 --no-deps \
    | python3 -c 'import json, sys; print(json.load(sys.stdin)["target_directory"])')/package

staged=$(mktemp -d)
trap 'rm -rf "$staged"' EXIT
scripts/stage-packages.py "$staged"

args=()
for c in "${crates[@]}"; do
    args+=(-p "$c")
    # An archive of an earlier run must not pass for this one's.
    rm -f "$packages/${c}-${version}.crate"
done
# shellcheck disable=SC2086
(cd "$staged" && CARGO_TARGET_DIR="${packages%/package}" cargo package --quiet --locked $verify "${args[@]}")

status=0
for c in "${crates[@]}"; do
    file="$packages/${c}-${version}.crate"
    [ -f "$file" ] || { echo "check-package-size: $file was not written" >&2; exit 1; }
    # A file the copy misses would show only when a release builds the archive.
    missed=$(comm -13 <(tar tzf "$file" | cut -d/ -f2- | LC_ALL=C sort) \
        <(cargo package --list --allow-dirty -p "$c" | grep -vxF .cargo_vcs_info.json | LC_ALL=C sort))
    if [ -n "$missed" ]; then
        echo "check-package-size: scripts/stage-packages.py leaves files of $c out:" >&2
        echo "$missed" >&2
        exit 1
    fi
    size=$(wc -c <"$file")
    awk -v c="$c" -v s="$size" -v l="$limit" \
        'BEGIN { printf "check-package-size: %-15s %5.2f MiB (limit %.0f MiB)\n", c, s / 1048576, l / 1048576 }'
    if [ "$size" -gt "$limit" ]; then
        echo "check-package-size: $c is over the limit: move code down a crate (ADR-22524 D7) or ask crates.io for a raised limit" >&2
        status=1
    fi
done
exit $status
