use v6;
use Test;

# `.^type_check(U)`: does the type itself check against U?
plan 8;

role R { }
class A does R { }
class B is A { }
subset S of Int;

ok B.^type_check(A), 'a parent class';
ok B.^type_check(R), 'a role of the parent';
nok A.^type_check(B), 'a child class';
ok Int.^type_check(Real), 'a role of a core type';
nok Int.^type_check(Str), 'an unrelated type';
nok Int.^type_check(5), 'a value';
nok Int.^type_check(S), 'a subset of it';
ok Int.^type_check(Mu), 'Mu';
