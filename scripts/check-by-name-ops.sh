#!/usr/bin/env bash
# Only the compiler's resolver builds an instruction that looks a name up
# (ADR-23781 D2).
#
#   scripts/check-by-name-ops.sh              fail on a construction site elsewhere
#   scripts/check-by-name-ops.sh --self-test  check the patterns
#
# An instruction such as `GetGlobal` carries a `ByNameReason`, the reason why
# the compiler could not give a place. `compiler/resolve.rs` is the one module
# that picks reasons. Everywhere else such an instruction may only be matched,
# with the reason ignored:
#
#   OpCode::GetGlobal(name_idx, _)          a pattern: fine
#   OpCode::GetGlobal(name_idx, reason)     refused: a construction, or a
#                                           pattern that could feed one
#
# Emit through a `Compiler::emit_*_by_name` function of `resolve.rs` instead. A
# use that fits none of them needs a new function there, with its reason.
set -euo pipefail

cd "$(dirname "$0")/.."

# Print `path:line: code` for every refused use in the `.rs` files under the
# current directory. An instruction may be spelled over several lines, so each
# file is read whole.
refused() {
    find "$@" -name '*.rs' \
        ! -path 'crates/mutsu-compiler/src/compiler/resolve.rs' \
        ! -path 'crates/mutsu-core/src/opcode/by_name_reason.rs' -print0 |
        LC_ALL=C sort -z |
        xargs -0 perl -0777 -ne '
            # Keep the offsets: a comment becomes blanks.
            s{//[^\n]*}{" " x length $&}ge;
            my %at;
            while (/\bOpCode::(?:GetGlobal|GetGlobalDeferred|SetGlobal|GetBareWord|GetBareWordOverScalar)\(([^()]*)\)/g) {
                my $start = $-[0];
                my @args = grep { length } map { s/^\s+|\s+$//gr } split /,/, $1;
                $at{$start} = 1 unless "@args" eq ".." or @args == 2 && $args[1] eq "_";
            }
            while (/\bOpCode::SetGlobalRaw\s*\{([^{}]*)\}/g) {
                my $start = $-[0];
                my @fields = grep { length } map { s/^\s+|\s+$//gr } split /,/, $1;
                $at{$start} = 1 if !(grep { $_ eq ".." } @fields) or grep { /^reason/ } @fields;
            }
            # The enum itself is only re-exported by opcode.rs, which also names
            # it as the type of the fields.
            if ($ARGV ne "crates/mutsu-core/src/opcode.rs") {
                $at{$-[0]} = 1 while /\bByNameReason\b/g;
            }
            for my $start (sort { $a <=> $b } keys %at) {
                my $line = 1 + (substr($_, 0, $start) =~ tr/\n//);
                my ($code) = substr($_, $start) =~ /^([^\n]*)/;
                print "$ARGV:$line: $code\n";
            }
        '
}

self_test() {
    local dir got
    dir=$(mktemp -d)
    trap 'rm -rf "$dir"' RETURN
    mkdir -p "$dir/src"
    cat >"$dir/src/refused.rs" <<'RS'
self.code.emit(OpCode::GetGlobal(idx, reason));
self.code.emit(OpCode::SetGlobal(
    idx,
    Reason::Temporary,
));
OpCode::GetBareWord(idx, _reason) => {}
OpCode::SetGlobalRaw { name_idx, constant: true, reason }
use crate::opcode::ByNameReason;
RS
    cat >"$dir/src/fine.rs" <<'RS'
OpCode::GetGlobal(..) => {}
OpCode::GetGlobal(idx, _) | OpCode::GetGlobalDeferred(idx, _) => {}
OpCode::SetGlobalRaw { name_idx: idx, .. } => {}
// OpCode::GetGlobal(idx, reason)
self.emit_read_by_name(idx);
RS
    got="$(cd "$dir" && refused src | cut -d: -f1,2 | tr '\n' ' ')"
    if [ "$got" != "src/refused.rs:1 src/refused.rs:2 src/refused.rs:6 src/refused.rs:7 src/refused.rs:8 " ]; then
        echo "check-by-name-ops self-test: unexpected sites: $got" >&2
        return 1
    fi
    echo "check-by-name-ops: self-test ok"
}

if [ "${1:-}" = --self-test ]; then
    self_test
    exit 0
fi

sites="$(refused crates src)"
if [ -n "$sites" ]; then
    printf '%s\n' "$sites" >&2
    cat >&2 <<'MSG'

  Only compiler/resolve.rs may build an instruction that looks a name up
  (ADR-23781 D2). See the head of scripts/check-by-name-ops.sh.
MSG
    exit 1
fi
echo "check-by-name-ops: only compiler/resolve.rs builds a by-name instruction"
