use Test;

# A routine of a package means the variable or constant of the package's body,
# also when the code around the call has one of the same name.

plan 45;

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

# What binds, shares or stores the package's variable leaves the caller's alone.
$z = 9;
class BA { my $z = 4; our sub f { my $q := $z; $q = 5; $z } }
is BA::f, 5, 'a bind takes the variable of the class';
is $z, 9, '... not the one of the main file';

module BB { my $z = 4; our sub f { my $q; $q := $z; $q = 5; $z } }
is BB::f, 5, 'so does a bind after the declaration';
is $z, 9, '... and the outer one is untouched';

grammar BC { constant $z = 4; our sub f { my $q := $z; $q } }
is BC::f, 4, 'a bind to the constant of a grammar';
is $z, 9, '... leaves the outer variable alone';

module SA { my $z = 1; our sub f { my $r = ($z = 3); $r + $z } }
is SA::f, 6, 'an assignment inside an expression stores in the module';
is $z, 9, '... not in the main file';

module SB { my $z; our sub f { $z //= 3 }; our sub g { $z } }
is SB::f, 3, 'so does //=';
is SB::g, 3, '... which the next routine sees';
is $z, 9, '... and the outer variable does not';

module SC { constant $z = [1, 2]; our sub f { my $t = $z; $t.push: 3; $z } }
is-deeply SC::f, [1, 2, 3], 'an array of a constant is shared';
is $z, 9, '... without the outer variable';

# A variable declared in an inner block of the package.
module IA { { my $z = 4; our sub f { { $z }() } } }
is IA::f, 4, 'a block in a routine reads the variable of the inner block';
module IB { { my constant $z = 4; our sub f { await start { $z } } } }
is IB::f, 4, '... also a constant, in a thread';
module IC { { my $z = 4; our sub f { (^2).map({ $z++ }).eager; $z } } }
is IC::f, 6, '... and writes it';
class ID { { my $z = 4; our sub f { my &c = { $z }; c } } }
is ID::f, 4, '... in a class too';
is $z, 9, 'the outer variable keeps its value';

# Beside a routine that reads the outer variable.
module OA { our sub g { $z } }
class OB { my $z = 4; our sub f { $z }; our sub w { $z = 5 } }
is OA::g, 9, 'a module without the variable reads the outer one';
is OB::f, 4, '... and a class with it its own';
OB::w;
is OB::f, 5, '... which another of its routines can change';
