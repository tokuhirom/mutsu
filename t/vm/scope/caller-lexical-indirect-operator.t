use Test;
use lib 't/lib-caller-lexical-op';
use CLOpVec;
use CLOpLook;

# `&CALLER::LEXICAL::("infix:<op>")` in a module routine names the operator
# its *caller's* scope sees: an operator the caller imported, not the one in
# the module's own scope. This is how `cmp-ok $a, '==', $b` finds a user
# `infix:<==>` (Math::Vector3D).

plan 4;

ok caller-op-eq(V.new(x => 1), V.new(x => 1)), 'the caller-imported multi operator is found';
nok caller-op-eq(V.new(x => 1), V.new(x => 2)), 'and its candidate decides';
is caller-op-plus(2, 3), 5, 'a built-in operator still resolves';
cmp-ok V.new(x => 3), '==', V.new(x => 3), 'cmp-ok with a caller-imported operator';
