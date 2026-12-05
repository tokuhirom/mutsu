use v6;
use Test;

# ADR-20166 (#20166): a top-level `BEGIN` that names a core exception type
# (`X::StubCode`, `X::UnitScope::Invalid`) runs at parse time. Source text a
# `Test` routine `EVAL`s in the caller (`throws-like 'helper()', ...`) reaches
# names the parse-time run cannot see yet, so such a `BEGIN` waits for the
# prologue once the unit has declared something. Every expectation is what
# rakudo prints.

BEGIN plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    my %r = run-code 'BEGIN { say X::StubCode.^name }; 1 +;';
    is %r<out>, "X::StubCode\n", 'a BEGIN naming a core exception type runs at parse time';
}

{
    my %r = run-code 'use Test; BEGIN plan 1; BEGIN throws-like q[sub foo;], X::UnitScope::Invalid, "dead"; 1 +;';
    like %r<out>, /^ '1..1' .* 'ok 1 - dead' /, 'a throws-like naming one, before the unit declares anything';
}

# The text names a routine of the unit: it still finds it.
sub wind { !!! }
BEGIN throws-like 'wind()', X::StubCode, 'a stub run by the text dies with X::StubCode';

my $seen;
BEGIN { $seen = X::AdHoc.^name }
is $seen, 'X::AdHoc', 'the unit sees what the BEGIN read';
