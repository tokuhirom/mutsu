use v6;
use Test;

# ADR-20166 (#20166): a pragma the compiler compiles to nothing (`use nqp`,
# `use soft`) leaves the BEGIN-time prologue nothing to run, so a
# later `BEGIN` of the program still runs at parse time. Every expectation
# is what rakudo prints.

plan 2;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
for <nqp soft> -> $pragma {
    is run-code("use $pragma; BEGIN say 'ran'; 1 +;"), "ran\n",
        "a BEGIN after use $pragma runs at parse time";
}
