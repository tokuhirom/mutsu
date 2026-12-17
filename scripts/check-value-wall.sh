#!/usr/bin/env bash
# Ratchet for the 3b-0 Value API wall (docs/nanbox-3b0-api-wall.md).
#
# Counts direct `Value::<Variant>` mentions OUTSIDE crates/mutsu-core/src/value/
# (the representation module), in src/ and crates/mutsu-core/src/. The count must only go down: this script fails when
# it rises above the recorded baseline, so no new direct variant use can land
# while the NaN-boxing migration is in flight.
#
# When your change lowers the count, run `scripts/check-value-wall.sh --update`
# and commit the new baseline together with it.
set -euo pipefail

cd "$(dirname "$0")/.."

BASELINE_FILE=scripts/value-wall-baseline.txt

# All 54 Value enum variants (crates/mutsu-core/src/value/mod.rs). `\bValue::` keeps
# `EnumValue::Int` etc. from matching; wall constructors/consts are
# lowercase or not variant names, so they never match.
VARIANTS='Int|BigInt|Num|Str|Bool|Range|RangeExcl|RangeExclStart|RangeExclBoth|GenericRange|Array|Hash|Rat|FatRat|BigRat|Complex|Set|Bag|Mix|CompUnitDepSpec|Package|Routine|Pair|ValuePair|Enum|Regex|RegexWithAdverbs|Sub|WeakSub|Instance|Junction|Seq|HyperSeq|RaceSeq|Slip|LazyList|Version|Promise|Channel|Nil|Whatever|HyperWhatever|Mixin|Capture|Uni|Proxy|ParametricRole|CustomType|CustomTypeInstance|Scalar|ContainerRef|LazyThunk|LazyIoLines|HashEntryRef'

# The wall is complete when this reaches 0. At 0 the `grep -v` matches nothing
# and exits 1, which under `set -euo pipefail` would abort the script — so
# tolerate it and let `wc -l` report the real (zero) count.
# Whole-line `//` comments are stripped before counting: prose that names a
# variant (e.g. "a plain `Value::Hash` already has native coverage") is not a
# wall violation, and a doc comment tripping the ratchet broke `make test` on a
# clean tree. Only full-line comments are dropped, never a trailing `// ...` on
# a code line -- a line such as `let u = "https://x"; Value::Int(1)` must still
# be counted, so the ratchet can never be weakened by appending a comment.
current=$( { grep -rEn "\bValue::(${VARIANTS})\b" src crates/mutsu-core/src crates/mutsu-compiler/src crates/mutsu-prims/src --include='*.rs' \
    | grep -v '^crates/mutsu-core/src/value/' \
    | sed -E 's/^[^:]+:[0-9]+://' \
    | grep -vE '^[[:space:]]*//' \
    | grep -oE "\bValue::(${VARIANTS})\b" \
    | wc -l; } || true)

if [[ "${1:-}" == "--update" ]]; then
    echo "$current" > "$BASELINE_FILE"
    echo "value-wall baseline updated: $current"
    exit 0
fi

baseline=$(cat "$BASELINE_FILE")

if (( current > baseline )); then
    echo "value-wall ratchet FAILED: $current direct Value:: variant uses outside crates/mutsu-core/src/value/ (baseline: $baseline)." >&2
    echo "New code must use the wall API (Value::view()/as_*/constructors) — see docs/nanbox-3b0-api-wall.md." >&2
    echo "Offending sites are findable with:" >&2
    echo "  grep -rnE '\\bValue::(${VARIANTS%%|*}|...)\\b' src crates/mutsu-core/src --include='*.rs' | grep -v '^crates/mutsu-core/src/value/'" >&2
    exit 1
elif (( current < baseline )); then
    echo "value-wall: $current direct uses (baseline $baseline) — lower the baseline: scripts/check-value-wall.sh --update"
else
    echo "value-wall: $current direct uses (== baseline)"
fi
