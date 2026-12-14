use Test;

plan 8;

# After `@a does R`, a method call on `@a` (a meta-method such as `.^name`
# included) leaves the variable bound to its Array node, not to a new Scalar
# around a mixin view (ADR-20967 §3.2). A routine that receives the variable
# and composes a role onto it hands nothing back by name either: the caller's
# variable already holds the composed node.

role Q { }
role AR { method clear() { self = () } }

my @a = 1, 2;
@a does Q;
is @a.^name, 'Array+{Q}', '.^name sees the role';
isnt @a.VAR.^name, 'Scalar', 'and the variable is still the Array, not a Scalar';
my @alias := @a;
@a.push(3);
is @alias.elems, 3, 'a binding taken earlier still sees writes';

sub compose(@x is raw) { @x does Q; 1 }
my @b = 1;
{ compose(@b) }
is @b.^name, 'Array+{Q}', 'a role composed in a callee reaches the caller';
isnt @b.VAR.^name, 'Scalar', 'and the caller variable is still the Array';

sub compose-raw($v is raw) { $v does Q }
my %h = a => 1;
compose-raw(%h);
ok %h ~~ Q, 'a raw scalar parameter composes onto the caller Hash';

my @c = 1, 2, 3;
@c does AR;
@c.clear;
is @c.elems, 0, 'self = () in a role method still empties the array';
isnt @c.VAR.^name, 'Scalar', 'and keeps the variable bound to the Array';
