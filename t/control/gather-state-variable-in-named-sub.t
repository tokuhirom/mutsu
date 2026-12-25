use v6;
use Test;

# A named sub declared in the body of a `gather` has that body as its outer
# scope: it reads the body's `state` variables too, not only its `my` ones
# (#24036).

plan 13;

is (gather { state $v = 'inner'; sub named { $v }; take named }).join, 'inner', 'a state scalar';
is (gather { state $v = 'inner'; sub named { my class Q { }; $v }; take named }).join, 'inner', 'in a sub with a class of its own';
is (gather { state @v = 1, 2; sub named { @v }; take named.elems }).join, '2', 'a state array';
is (gather { state %v = a => 1; sub named { %v<a> }; take named }).join, '1', 'a state hash';
is (gather { { state $v = 'inner'; sub named { $v }; take named } }).join, 'inner', 'in a block of the body';
is (gather { for 1..2 { state $v = 5; sub named { $v++ }; take named } }).join(','), '5,6', 'in a loop of the body';
is (gather { state $v = 'inner'; sub named { $v = 3 }; named; take $v }).join, '3', 'the sub writes it';
is (gather { my $w = 1; state $v = 'inner'; sub named { $v ~ $w }; $v = 'set'; take named }).join, 'set1', 'a store after the declaration';
is (lazy gather { state $v = 'inner'; sub named { $v }; take named })[0], 'inner', 'a lazy gather';

my $v = 'outer';
is (gather { state $v = 'inner'; sub named { $v }; take named }).join, 'inner', 'over an outer variable of the name';
is $v, 'outer', '... which keeps its value';
is (gather { sub named { $v }; take named }).join, 'outer', 'the outer variable is read without one';

sub f { gather { state $v = 0; sub named { ++$v }; take named } }
is (f().join, f().join).join(','), '1,1', 'each closure of a routine has its own';
