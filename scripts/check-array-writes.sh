#!/usr/bin/env bash
# Ratchet on raw writes into an Array node's element vector (ADR-19506).
#
# A store into a real Array element must go through the store primitive
# (`crates/mutsu-core/src/value/array_nil_store.rs`), which applies ADR-0049's `Nil` decay. The
# raw writers (`ArrayData::items_raw_mut`, `ArrayData::live_mut`) skip it; they
# are right for nqp slots, binding and cell promotion, and wrong for a store.
# Outside `crates/mutsu-core/src/value/`, each file may use them at most as often as its
# baseline file allows, and a file with no baseline not at all.
#
# The baseline is one file per source file under `scripts/array-writes.d/`
# (the path with `/` spelled `__` plus `.count`, holding the allowed count), so parallel PRs
# that move different writers never edit the same line. A count below the
# baseline passes; lower or delete the baseline file in the PR that drops it.
#
#   scripts/check-array-writes.sh   # `make check-array-writes`
set -euo pipefail

cd "$(dirname "$0")/.."

baseline_dir=scripts/array-writes.d
# `live_mut` is `pub(super)` and `items_raw_mut` is gone (ADR-19506 slice 3,
# #21155), so the compiler already refuses both outside `value`; the
# scan stays as the net for a re-widened visibility.
pattern='\.(items_raw_mut|live_mut)\(\)'
status=0

counts=$(git grep --untracked -cE "$pattern" -- 'src/**/*.rs' 'crates/mutsu-core/src/**/*.rs' 'crates/mutsu-compiler/src/**/*.rs' 'crates/mutsu-prims/src/**/*.rs' \
    ':!crates/mutsu-core/src/value/**' || true)

while IFS=: read -r file count; do
    [ -z "$file" ] && continue
    key=${file//\//__}.count
    allowed=0
    if [ -f "$baseline_dir/$key" ]; then
        allowed=$(tr -dc '0-9' <"$baseline_dir/$key")
        allowed=${allowed:-0}
    fi
    if [ "$count" -gt "$allowed" ]; then
        echo "check-array-writes: $file has $count raw Array element write(s), baseline $allowed." >&2
        echo "  Store through ArrayData::store_elem / decay_nil_elems (crates/mutsu-core/src/value/array_nil_store.rs)," >&2
        echo "  or, for a bind/nqp/cell-promotion slot write, justify it and raise $baseline_dir/$key." >&2
        status=1
    fi
done <<<"$counts"

exit "$status"
