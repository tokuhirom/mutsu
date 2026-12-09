use Test;

# ADR-11276 §9.230: `.can` of a `Sub`, a multi's `Routine` and a `Block` is
# `Mu.can`'s row, which reads the method table, not a list of method names
# kept beside it.

plan 12;

sub f($x) { $x }
multi g(Int $x) { 1 }
multi g(Str $x) { 2 }
my $b = { 1 };

ok &f.can('assuming'), 'a sub can assuming';
ok &f.can('signature'), 'a sub can signature';
ok &f.can('wrap'), 'a sub can wrap';
ok &f.can('soft'), 'a sub can soft';
ok &f.can('yada'), 'a sub can yada';
ok &f.can('map'), 'a sub can map (Any)';
nok &f.can('callwith'), 'callwith is not a method';
nok &f.can('nosuch'), 'nor is an unknown name';

ok &g.can('candidates'), 'a multi can candidates';
nok &g.can('callwith'), 'a multi cannot callwith';

ok $b.can('arity'), 'a block can arity';
nok $b.can('wrap'), 'a block cannot wrap';
