use Test;

# A routine of a package means the variable or constant of the package's body,
# also when the code around the call has one of the same name.

plan 24;

my $z = 9;

module V { my $z = 4; our sub f { my &c = { $z }; c } }
is V::f, 4, 'a block in a routine hands out the variable of the module';

module RW { my $z = 4; our sub f is rw { $z }; our sub g { $z } }
RW::f() = 5;
is RW::g, 5, 'an rw routine hands out the container of the module variable';
is $z, 9, '... and not the one of the main file';

module RR { my $z = 4; our sub f { my &c = -> { return-rw $z }; c } }
is RR::f, 4, 'return-rw in a block of a routine';

module Typed { my Int $z = 4; our sub f is rw { $z } }
dies-ok { Typed::f() = 'a' }, 'the container keeps the type of the variable';

module C { constant $z = 4; our sub f { $z }; our sub g { my &c = { $z }; c } }
is C::f, 4, 'a routine reads the constant of its module';
is C::g, 4, '... and so does a block in it';
is $C::z, 4, '... which has its qualified name';

module D { constant $z = 5; our sub f { $z } }
is D::f, 5, 'a second module has a constant of its own';
is C::f, 4, '... and the first keeps its own';

module M { constant $z = 4; our sub f { (^3).map({ $z + $_ }).List } }
is-deeply M::f, (4, 5, 6), 'a map block reads the constant';

module T { constant $z = 4; our sub f { await start { $z } } }
is T::f, 4, 'a thread reads the constant';

module W { constant $z = 4; our sub a { $z = 7 }; our sub b { $z++ }; our sub c { my &c = { $z++ }; c } }
dies-ok { W::a() }, 'a routine cannot assign to the constant';
dies-ok { W::b() }, '... or increment it';
dies-ok { W::c() }, '... nor can a block in it';
is $z, 9, 'the variable of the main file is untouched';

module N { constant $z = 3; { my $z = 5; our sub g { $z } }; our sub h { $z } }
is N::g, 5, 'a my nearer than the constant wins';
is N::h, 3, '... in its block only';

module P { constant $z = 4; our sub m($z is copy) { my &c = { $z++ }; c; $z } }
is P::m(6), 7, 'a parameter named like the constant is writable';

class K { constant $z = 4; method m { $z }; method n { my $z = 1; (^2).map({ $z++ }).eager; $z } }
is K.m, 4, 'a method reads the constant of its class';
is K.n, 3, '... and may have a variable of the name';

role R { my constant $z = 4; method m { $z }; method w { $z = 5 } }
class RC does R { }
$z = 8;
is RC.m, 4, 'a role constant is not the outer variable, assigned later';
dies-ok { RC.w }, '... and stays a constant';
is $z, 8, 'the outer variable can still be assigned to';
