use v6;
use Test;

# #24491: a multi family that left its scope refuses what no candidate takes,
# also when a candidate unpacks its Capture with a sub-signature.

plan 3;

sub family() {
    no worries;
    multi f(|c(Int $a)) { "int $a" }
    multi f(|c(Str $a)) { "str $a" }
    &f
}

my &f = family();
is f(1), 'int 1', 'the Int candidate';
is f('x'), 'str x', 'the Str candidate';
throws-like { f(1.5) }, X::Multi::NoMatch, 'no candidate takes a Rat';
