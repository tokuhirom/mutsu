use Test;
use lib 't/lib';

# A custom attribute trait of a class composing a role that has a body runs
# once, with its argument bound, even when the argument names a declaration of
# the class body (#21473). Expected answers are rakudo 2026.11's.

plan 3;

use RoleAttrTraitOnce;

class C does WithBody {
    my sub m($v) { $v + 1 }
    has $.x is tagged(&m);
}

is-deeply @RoleAttrTraitOnce::seen, ['Sub'], 'the trait ran once, with the Sub';

# A role body that names the class still sees the class's attributes, with
# their traits applied, while it runs.
my @in-body;
multi sub trait_mod:<is>(Attribute $a, :$marked!) { $a.set_build(-> | { 42 }) }
role Looks { @in-body.push: ::?CLASS.^attributes.map(*.name).join(',') }
class D does Looks {
    has $.y is marked;
    has $.z;
}
is @in-body.join, '$!y,$!z', 'a body naming ::?CLASS sees the attributes';
is D.new.z, Any, '... and the class still builds';
