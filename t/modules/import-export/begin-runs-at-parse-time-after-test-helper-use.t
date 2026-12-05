use v6;
use Test;

# ADR-20166 (#20166): a `use` of a `Test::`-namespaced helper module (roast's
# Test::Util) loads at parse time like any other module, so a top-level
# `BEGIN` after it, even one calling what it exports, runs at parse time
# instead of waiting for the mainline. Every expectation is what rakudo
# prints.

plan 3;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
{
    my %r = run-code 'use Test::ParseTimeHelper; BEGIN say helper-greeting(); 1 +;';
    is %r<out>, "hello from the helper\n", 'a BEGIN calling the helper runs at parse time';
}

{
    my %r = run-code 'use Test::ParseTimeHelper; BEGIN say "later"; 1 +;';
    is %r<out>, "later\n", 'a later BEGIN is not held back by the helper';
}

{
    my %r = run-code 'use Test::ParseTimeHelper; say helper-greeting();';
    is %r<out>, "hello from the helper\n", 'the mainline still sees the import';
}
