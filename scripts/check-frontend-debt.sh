#!/usr/bin/env bash
# Ratchet for the frontend debt ADR-15334 retires (section 3.3). Fails when a count rises above
# its ceiling; a PR that lowers a count lowers the ceiling in the same change, and a PR that does
# not touch a count never edits its file (a drop must not require a re-cut, so a count below its
# ceiling only prints a reminder). Ceilings live one metric per file in scripts/frontend-debt.d/.
#
#   synthetic-block-sites   lines in src/parser naming `SyntheticBlock` (producers and matchers)
#   internal-name-literals  distinct `"__...` literals in src/parser
#   param-placeholder-spellings  quoted placeholder-name spellings outside crates/mutsu-syntax/src/ast.rs (ADR-15761)
#   lvalue-call-spellings  quoted `__mutsu_*lvalue` call spellings outside crates/mutsu-syntax/src/lvalue_call.rs (ADR-17198)
#   view-lines           lines of crates/mutsu-syntax/src/rakuast/view.rs
#   synthetic-block-consumers  code lines outside src/ast naming `SyntheticBlock`, other than one
#                        building it (`SyntheticBlock(vec![`) or a comment: ADR-21128, a consumer learns which
#                        desugaring a block is from a reader or a typed variant in src/ast
#
# ADR-15334 Amendment 5: the counts are executable IR and the .AST view, not debt; the ceilings are
# pinned at their 2026-10-31 values and may only fall. The check stays.
set -euo pipefail

cd "$(dirname "$0")/.."
D=${FRONTEND_DEBT_DIR:-scripts/frontend-debt.d}
# The parser crate (ADR-21905).
S=crates/mutsu-syntax/src

count_synthetic_block_sites() { grep -rn 'SyntheticBlock' $S/parser | wc -l; }
count_internal_name_literals() { { grep -rhoE '"__[A-Za-z0-9_]+' $S/parser || true; } | sort -u | wc -l; }
# Quoted spellings of a parameter placeholder name outside ast.rs (ADR-15761).
count_param_placeholder_spellings() {
    { git grep -nE '"__(subsig|type_only|literal|type_capture)__' -- src $S ":!$S/ast.rs" || true; } | wc -l
}
# Quoted spellings of a write-through call name outside lvalue_call.rs (ADR-17198).
count_lvalue_call_spellings() {
    { git grep -nE '"__mutsu_(assign|incdec|index_assign|index_delete)_[a-z_]*lvalue"' -- src $S ":!$S/lvalue_call.rs" || true; } | wc -l
}
count_view_lines() { wc -l <$S/rakuast/view.rs; }
# Lines outside src/ast that name `SyntheticBlock` other than to build one (ADR-21128).
count_synthetic_block_consumers() {
    { git grep -n 'SyntheticBlock' -- src $S ":!$S/ast" ":!$S/ast.rs" || true; } \
        | { grep -vE 'SyntheticBlock\(vec!\[|^[^:]+:[0-9]+:[[:space:]]*//' || true; } | wc -l
}

# check_metric NAME COUNT -> 0 ok, 1 above ceiling
check_metric() {
    local name=$1 count=$2 ceiling
    ceiling=$(tr -d '[:space:]' <"$D/$name.txt")
    if [ "$count" -gt "$ceiling" ]; then
        echo "check-frontend-debt: $name is $count, above its ceiling $ceiling ($D/$name.txt)" >&2
        echo "  ADR-15334 Amendment 5 pins this ceiling; a change must not raise it." >&2
        return 1
    fi
    if [ "$count" -lt "$ceiling" ]; then
        echo "check-frontend-debt: $name is $count, below its ceiling $ceiling: lower $D/$name.txt to $count"
    fi
}

if [ "${1:-}" = --self-test ]; then
    t=$(mktemp -d)
    trap 'rm -rf "$t"' EXIT
    D=$t
    echo 5 >"$t/m.txt"
    check_metric m 5 >/dev/null
    check_metric m 4 | grep -q 'lower' || { echo "self-test: no reminder below the ceiling" >&2; exit 1; }
    if check_metric m 6 2>/dev/null; then echo "self-test: a rise passed" >&2; exit 1; fi
    echo "check-frontend-debt self-test: ok"
    exit 0
fi

rc=0
check_metric synthetic-block-sites "$(count_synthetic_block_sites)" || rc=1
check_metric internal-name-literals "$(count_internal_name_literals)" || rc=1
check_metric param-placeholder-spellings "$(count_param_placeholder_spellings)" || rc=1
check_metric lvalue-call-spellings "$(count_lvalue_call_spellings)" || rc=1
check_metric view-lines "$(count_view_lines)" || rc=1
check_metric synthetic-block-consumers "$(count_synthetic_block_consumers)" || rc=1
exit $rc
