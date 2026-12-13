use Test;
use lib 't/lib';

# A plain sub whose parameter type names a `constant` alias of a
# compound-named class its module declares is registered twice: by the hoist
# pass, which has not seen the alias yet, and in source order, which resolves
# it to the class. The second registration is the same declaration, not a
# redeclaration (#21926). Checked against rakudo 2026.11.

plan 5;

use HoistedAliasParamSub;

is take-thing(Thing.new(:v(1))), 'took 1', 'the module loads and the sub binds the aliased class';
is take-thing-d(Thing.new(:v(2))), 'definite 2', 'with a definiteness smiley too';
my $other = 'x';
throws-like { take-thing($other) }, X::TypeCheck::Binding::Parameter,
    'another type is still refused';
throws-like { take-thing-d(Thing) }, X::Parameter::InvalidConcreteness,
    'the smiley still refuses the type object';
is &take-thing.signature.params[0].type.^name, 'HoistedAliasParamSub::Inner::Thing',
    'the parameter reports the aliased class';
