use v6;
use Test;

# ADR-20414: a nested BEGIN that reaches a `:D` scalar of its block
# (`my Int:D $x = 3`) runs at parse time. The scalar holds its nominal type
# object then, and the declaration's run-time initializer overwrites what the
# BEGIN leaves in it. Every expectation is what rakudo prints.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after it: its output precedes the error only if it ran at
# parse time.
is run-code('{ my Int:D $x = 3; BEGIN say $x.raku; 1 +; }'), "Int\n",
    'a nested BEGIN reaching a :D scalar runs at parse time';

{
    my Int:D $x = 3;
    my $c;
    BEGIN { $x = 5; $c = $x }
    is $c, 5, 'the BEGIN assigns a defined value';
    is $x, 3, 'the initializer overwrites it';
    $x = 7;
    is $x, 7, 'the variable is assignable';
    throws-like { $x = Nil }, X::TypeCheck::Assignment, 'and keeps its :D constraint';
}

sub f { my Str:D $s = 'ok'; my $seen; BEGIN { $seen = $s.raku }; ($seen, $s) }
is-deeply f(), ('Str', 'ok'), 'a routine: BEGIN sees the type object';
is-deeply f(), ('Str', 'ok'), 'on every call';

my $later;
{
    my Int:D $y = 1;
    BEGIN { $y = 2 }
    BEGIN { $later = $y }
    is $later, 2, 'a later BEGIN sees what an earlier one left';
    is $y, 1, 'the initializer still wins';
}
