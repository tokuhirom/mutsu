use v6;
use Test;

# ADR-20414: a `multi` candidate of an operator (`infix:<+>`) the program
# declares is no BEGIN-time prologue effect. A `BEGIN` after it runs at parse
# time with the operator's family installed for its run, so its operators see
# the unit's candidates and fall back to the core operator otherwise. So does
# a family that extends a core routine (`multi sub say`). Every expectation is
# what rakudo prints.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
is run-code('multi sub infix:<+>(Str $a, Str $b) { "cat" }; BEGIN say "a" + "b"; 1 +;'),
    "cat\n", 'a BEGIN after an operator multi runs at parse time';
is run-code('multi sub infix:<+>(Str $a, Str $b) { "cat" }; BEGIN say "early"; 1 +;'),
    "early\n", 'so does one that uses no operator';

multi sub infix:<+>(Str $a, Str $b) { 'cat' }
my ($cat, $sum);
BEGIN { $cat = 'a' + 'b'; $sum = 1 + 2 }
is $cat, 'cat', 'the BEGIN sees the candidate';
is $sum, 3, 'and the core operator for other arguments';

my ($nested, $outer);
{
    multi sub infix:<~>(Int $a, Int $b) { 'nested' }
    BEGIN $nested = (1 ~ 2) ~ ' ' ~ ('a' ~ 'b');
}
BEGIN $outer = 1 ~ 2;
is $nested, 'nested ab', 'a nested scope candidate is seen inside its scope';
is $outer, '12', 'and not outside it';

my $said = run-code('multi sub say(Str $x) { print "mine $x\n" }; BEGIN { say "x"; say 1 }; 1 +;');
is $said, "mine x\n1\n", 'a BEGIN calling a core routine the unit extends sees both';

# The closed analysis takes a re-dispatcher named as a bare term; the BEGIN
# itself still waits for the prologue, which ADR-20879 is about.
sub wraps {
    sub wp { 'p' }
    BEGIN &wp.wrap(-> { 'w' ~ callsame });
    wp()
}
is wraps(), 'wp', 'a BEGIN wrapper may name callsame';
