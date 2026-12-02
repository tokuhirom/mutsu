use Test;

# `$?ROLE` and `$?CLASS` are lexicals of a role or class body. An `EVAL`
# sees them only where a role or class encloses it lexically: in a method or
# in the type body itself. A sub that a role's or class's method calls does
# not see its caller's, and neither does the unit: rakudo raises X::Undeclared
# at compile time (#16099). Every expected value was checked against rakudo.

plan 9;

role R { method m { EVAL q[$?ROLE.^name] } }
class F does R { }
is F.new.m, 'R', '$?ROLE in an EVAL inside a role method';

class C { method m { EVAL q[$?CLASS.^name] } }
is C.new.m, 'C', '$?CLASS in an EVAL inside a class method';

my $in-body;
class E { $in-body = EVAL q[$?CLASS.^name] }
is $in-body, 'E', '$?CLASS in an EVAL in the class body';

sub role-callee { (try EVAL q[$?ROLE.^name]) // 'nv-role' }
role Rl { method m { role-callee() } }
class Cl does Rl { }
is Cl.new.m, 'nv-role', 'a sub a role method calls does not see $?ROLE';

sub class-callee { (try EVAL q[$?CLASS.^name]) // 'nv-class' }
class D { method m { class-callee() } }
is D.new.m, 'nv-class', 'a sub a class method calls does not see $?CLASS';

throws-like { EVAL q[$?ROLE] }, X::Undeclared, 'the unit has no $?ROLE';

role R5 { method m { my $c = { EVAL q[$?ROLE.^name] }; $c() } }
class G does R5 { }
is G.new.m, 'R5', 'a block inside the role method still sees it';

class H { method m { sub inner { EVAL q[$?CLASS.^name] }; inner() } }
is H.new.m, 'H', 'a sub declared inside the method is lexically inside the class';

is EVAL(q[role Inner { method n { $?ROLE.^name } }; class K does Inner { }; K.new.n]), 'Inner',
    'a role the snippet declares binds its own $?ROLE';
