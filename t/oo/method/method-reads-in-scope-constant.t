use Test;

# A method reads a constant of an enclosing scope that is still in scope, not
# the slot of a block that has already closed (#22972).
plan 3;

{ my constant Inner = 5; }
module N { our constant DateTime = 7; }
class Y {
    method dt { DateTime.^name }
}
my constant Mine = 9;
class Z { method mine { Mine } }

is Y.dt, 'DateTime', 'a closed package block constant does not shadow a core type';
is Z.mine, 9, 'an enclosing my constant in scope is read';
is Y.new.dt, 'DateTime', 'and from an instance';
