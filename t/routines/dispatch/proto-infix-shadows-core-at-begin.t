use v6;
use Test;
use lib 't/lib';
use ProtoInfixShadowsCore;

# A program's top-level `use` imports at parse time (ADR-17558 §7.19). A
# module's `proto sub infix:<div>` shadows the core operator from then on:
# for a `BEGIN` that runs during the parse, and for the unit's own code
# (#20131). Before, both got X::Multi::Ambiguous between the core candidate
# and the imported one.

plan 4;

my $at-begin = BEGIN 42 div 9;
is $at-begin, 33, 'a BEGIN after the use dispatches to the proto family';
is 42 div 9, 33, 'so does the unit\'s own code';
throws-like { 42.2 div 9 }, X::Multi::NoMatch, 'no candidate takes a Rat: NoMatch, no core fallback';
is BEGIN { try 42.2 div 9; $!.^name }, 'X::Multi::NoMatch', 'nor at BEGIN time';
