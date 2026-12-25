use Test;

# A role's methods call the `sub`s of that role's body, also when another role
# of the class declares one of the same name (#23933).

plan 8;

role R { my sub p($x) { "r$x" }; method m { p(1) } }
role S { my sub p($x) { "s$x" }; method n { p(1) } }
class Both does R does S { }
is Both.m, 'r1', 'the first role';
is Both.n, 's1', 'the second role';

class Parent does R { }
class Child is Parent does S { }
is Child.m, 'r1', 'the role of the parent';
is Child.n, 's1', 'the role of the child';

role Counts { my $n = 10; my sub next { ++$n }; method c { next() } }
role Names { my $n = 'a'; my sub next { $n ~= 'b' }; method d { next() } }
class Two does Counts does Names { }
Two.c;
Two.d;
is Two.c, 12, 'each sub has the variables of its own body';
is Two.d, 'abb', 'the other one too';

role Pkg { sub q() { 1 }; method pk { &q.package.^name } }
class Own does Pkg { sub q() { 2 }; method own { &q.package.^name } }
is Own.pk, 'Pkg', "the package of a role body's sub is the role";
is Own.own, 'Own', "the class's sub of the same name is in the class";
