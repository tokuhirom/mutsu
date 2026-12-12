use lib 't/lib';
use Test;
use ConstRoleAlias;

# `does Shape`, where `Shape` is an imported constant aliasing a role, composes
# the role. The class header resolved the constant to the role's name in its
# parent list but not in its `does` list, so the two no longer matched by name
# and the role was taken for an `is Shape` pun: its stub `area` then demanded
# an implementation from the role itself (#21442).

plan 5;

class Square does Shape {
    has $.side = 2;
    method area { $!side * $!side }
}

is Square.new.area, 4, 'class composing a constant-aliased role implements its stub';
ok Square.new ~~ Shape, 'instance does the aliased role';
is Square.^roles.map(*.^name).join(','), 'ConstRoleAlias::Kernel::Shape',
    'the composed role is the original one';
nok Square.^parents.grep(*.^name eq 'ConstRoleAlias::Kernel::Shape'),
    'the role is composed, not inherited as a pun';
ok is-shape-like(Square.new), 'the module closure over the constant still matches';
