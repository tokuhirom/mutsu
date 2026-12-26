use v6;
use Test;

# `.^roles` answers a role with the values it was composed with, not a type
# object that spells them (#24670).

plan 23;

role R[$n] { }
class A does R[3] { }
my \r = A.^roles[0];

is-deeply r.^role_arguments, (3,), 'the argument is a value';
is r.^role_arguments[0] + 1, 4, 'and works as one';
is r.^name, 'R[Int]', 'the name shows its type';
ok r === R[3], 'the role is the one an expression writes';
nok r === R[4], 'and not one with another argument';
ok A ~~ r, 'the class does it';

class Text does R["x y"] { }
is-deeply Text.^roles[0].^role_arguments, ("x y",), 'a string';

class ListArg does R[(1, 2)] { }
is-deeply ListArg.^roles[0].^role_arguments, ((1, 2),), 'a list';

class RatArg does R[1.5] { }
is-deeply RatArg.^roles[0].^role_arguments, (1.5,), 'a Rat';

class Truth does R[True] { }
is-deeply Truth.^roles[0].^role_arguments, (True,), 'a Bool';

class TypeArg does R[Int] { }
is-deeply TypeArg.^roles[0].^role_arguments, (Int,), 'a type';

role Two[$x, $y] { }
class Both does Two[Int, 7] { }
is-deeply Both.^roles[0].^role_arguments, (Int, 7), 'a type and a value';

class Heir is A { }
is-deeply Heir.^roles[0].^role_arguments, (3,), 'through a parent class';

class Several does R[1] does Two[2, 3] { }
is-deeply Several.^roles.map({ .^role_arguments.List }).List, ((2, 3), (1,)), 'several roles';

# A value with a role mixed in.
is-deeply (5 but R[6]).^roles[0].^role_arguments, (6,), 'a mixin';
is-deeply (A.new but Two[8, 9]).^roles.head(2).map({ .^role_arguments.List }).List,
    ((8, 9), (3,)), 'a mixin on an object of a class with a role';

# A role that does a role.
role Fixed does R[2] { }
class ThroughFixed does Fixed { }
is-deeply ThroughFixed.^roles.map(*.^name).List, ('Fixed', 'R[Int]'), 'a role that does a role';
is-deeply ThroughFixed.^roles[1].^role_arguments, (2,), 'its argument';
is-deeply Fixed.^roles[0].^role_arguments, (2,), 'the role asked itself';

role Pass[$n] does Two[$n, 2] { }
class ThroughPass does Pass[7] { }
is ThroughPass.^roles.elems, 2, 'a parameter passed on lists the role once';
is ThroughPass.^roles[0].^name, 'Pass[Int]', 'after the one that passes it';

# An object the role is mixed into in place, and a role with a type argument.
my $object = A.new;
$object does R[4];
is-deeply $object.^roles.map({ .^role_arguments.List }).List, ((4,), (3,)), '`does` on an object';
role Of[::T] { }
is-deeply (A.new but Of[Int]).^roles[0].^role_arguments, (Int,), 'a type mixed into an object';
