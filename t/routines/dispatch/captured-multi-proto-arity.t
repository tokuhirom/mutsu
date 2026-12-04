use Test;

# A multi dispatcher taken as a value and called after its declaring scope
# has gone dispatches as a by-name call does (#20221):
# - it answers its declared proto's signature;
# - a single candidate is still dispatched to, not bound directly, so a
#   dispatch-only check such as a native `is rw` refusal applies;
# - a call its proto's arity refuses dies with the proto's binding error.

plan 8;

sub make-g {
    my proto sub g(Mu $, Mu $, Mu $?, *%) {*}
    my multi sub g($a, $b) { "two" }
    &g
}
my $g = make-g();
is $g.signature.raku, ':(Mu $, Mu $, Mu $?, *%)', "the dispatcher answers its proto's signature";
is $g(1, 2), 'two', 'it dispatches';
throws-like { $g(1) }, Exception,
    message => 'Too few positionals passed; expected 2 or 3 arguments but got 1',
    "too few arguments for the proto die with its binding error";
throws-like { $g(1, 2, 3, 4) }, Exception,
    message => 'Too many positionals passed; expected 2 or 3 arguments but got 4',
    'so do too many';

sub make-lone {
    my multi sub lone(atomicint $t is rw) { "atomic" }
    &lone
}
my $lone = make-lone();
my atomicint $a = 1;
is $lone($a), 'atomic', 'a lone candidate is called';
my $plain = 1;
throws-like { $lone($plain) }, X::Multi::NoMatch,
    'and refuses what a dispatch refuses';

sub make-typed {
    my multi sub typed(Int $x) { "int" }
    &typed
}
my $typed = make-typed();
is $typed(3), 'int', 'a lone typed candidate';
throws-like { $typed('s') }, X::Multi::NoMatch, 'a type mismatch is X::Multi::NoMatch';
