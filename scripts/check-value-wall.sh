#!/usr/bin/env bash
# Ban on direct `Value::<Variant>` mentions outside the representation module
# (the 3b-0 Value API wall, docs/nanbox-3b0-api-wall.md).
#
# Everything outside crates/mutsu-core/src/value/ goes through the wall API:
# `Value::view()`, the `as_*` accessors and the constructors. This script
# started as a ratchet over a recorded count; the count reached zero, so a new
# direct use is a failure, not a number to compare.
#
#   scripts/check-value-wall.sh      # `make check-value-wall`, part of
#                                    # `make checks` and a CI step
set -euo pipefail

cd "$(dirname "$0")/.."

# All 54 Value enum variants (crates/mutsu-core/src/value/mod.rs). `\bValue::` keeps
# `EnumValue::Int` etc. from matching; wall constructors/consts are
# lowercase or not variant names, so they never match.
VARIANTS='Int|BigInt|Num|Str|Bool|Range|RangeExcl|RangeExclStart|RangeExclBoth|GenericRange|Array|Hash|Rat|FatRat|BigRat|Complex|Set|Bag|Mix|CompUnitDepSpec|Package|Routine|Pair|ValuePair|Enum|Regex|RegexWithAdverbs|Sub|WeakSub|Instance|Junction|Seq|HyperSeq|RaceSeq|Slip|LazyList|Version|Promise|Channel|Nil|Whatever|HyperWhatever|Mixin|Capture|Uni|Proxy|ParametricRole|CustomType|CustomTypeInstance|Scalar|ContainerRef|LazyThunk|LazyIoLines|HashEntryRef'

# Whole-line `//` comments are dropped: prose that names a variant (e.g. "a
# plain `Value::Hash` already has native coverage") is not a violation. Only
# full-line comments are, never a trailing `// ...` on a code line, so a line
# such as `let u = "https://x"; Value::Int(1)` is still found and appending a
# comment cannot hide a use.
#
# No match makes `grep` exit 1, which `pipefail` would turn into a failure of
# the script; any other status is a real error and stays one.
none_is_fine() { "$@" || [[ $? -eq 1 ]]; }

sites=$(none_is_fine grep -rnE "\bValue::(${VARIANTS})\b" \
        src crates/mutsu-core/src crates/mutsu-compiler/src --include='*.rs' \
    | none_is_fine grep -v '^crates/mutsu-core/src/value/' \
    | none_is_fine grep -vE '^[^:]+:[0-9]+:[[:space:]]*//')

if [[ -n "$sites" ]]; then
    echo "value-wall FAILED: direct Value:: variant use outside crates/mutsu-core/src/value/:" >&2
    echo "$sites" >&2
    echo "Use the wall API (Value::view()/as_*/constructors) instead; see docs/nanbox-3b0-api-wall.md." >&2
    exit 1
fi
echo "value-wall: no direct variant use outside crates/mutsu-core/src/value/"
