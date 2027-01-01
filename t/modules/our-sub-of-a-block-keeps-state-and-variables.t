use Test;

# An `our sub` of a block in a package's body holds the routines and variables
# of the block: what it calls runs after the block's end.

plan 27;

# The `state` of a routine beside it is one for all calls.
class S1 { { my sub h { state $n = 0; ++$n }; our sub f { h() } } }
is (S1::f(), S1::f(), S1::f()).join, '123', 'state of a sibling sub';

class S2 { { my sub h($x) { state $n = 0; $n += $x }; our sub f { h(2) ~ h(1) } } }
is (S2::f(), S2::f()).join(' '), '23 56', 'two calls in each call';

module S3 { { my sub h { state %c; ++%c<a> }; our sub f { h() } } }
is (S3::f(), S3::f(), S3::f()).join, '123', 'a state hash, in a module';

class S4 { { my sub h { $++ }; our sub f { h() } } }
is (S4::f(), S4::f(), S4::f()).join, '012', 'an anonymous state variable';

class S5 { { my sub h { state $n = 0; ++$n }; our sub f { h() }; our sub g { h() } } }
is (S5::f(), S5::g(), S5::f()).join, '123', 'two subs share the sibling';

class S6 { { my sub h { state $n = 0; ++$n }; my sub i { h() }; our sub f { i() } } }
is (S6::f(), S6::f(), S6::f()).join, '123', 'through another sibling';

class S7 { { my sub h { state $n = 0; ++$n }; our sub f { &h } } }
is (S7::f()(), S7::f()(), S7::f()()).join, '123', 'through its code object';

# An assignment to what the sibling answers.
class A1 { { my $v = 1; my sub h is rw { $v }; our sub f { h() = 5; $v } } }
is A1::f(), 5, 'an assignment to the call of an is rw sibling';

class A2 { { my @v = 1, 2; my sub h is rw { @v[0] }; our sub f { h() = 5; @v } } }
is-deeply A2::f(), [5, 2], '... which answers an element';

class A3 { { my $v = 1; my sub h is rw { $v }; our sub f { h() = 5; h()++; h() += 2; $v } } }
is A3::f(), 8, '... beside other writes';

# EVAL means the variable of the block.
class E1 { my $z = 4; if 1 { my $z = 14; our sub f { EVAL q[$z] } } }
is E1::f(), 14, 'EVAL reads the scalar of the block';

class E2 { my $z = 4; if 1 { my $z = 14; our sub f { EVAL q[$z++]; $z } } }
is E2::f(), 15, '... and writes it';

module E3 { my @z = 4; if 1 { my @z = 14; our sub f { EVAL q[@z.push(3)]; @z } } }
is-deeply E3::f(), [14, 3], '... an array in a module';

module E4 { my %z = a => 4; if 1 { my %z = a => 14; our sub f { EVAL q[%z<a>] } } }
is E4::f(), 14, '... a hash';

module E5 { my \z = 4; if 1 { my \z = 14; our sub f { EVAL q[z] } } }
is E5::f(), 14, '... a sigilless variable';

class E6 { my $z = 4; if 1 { my $z = 14; our sub f { EVAL q[my $q = 1; if $q { $z }] } } }
is E6::f(), 14, '... from a block in the string';

class E7 { my $z = 4; if 1 { my $z = 14; method f { EVAL q[$z] } } }
is E7.f, 14, 'EVAL in a method of the block';

class E8 { my @z = 4; if 1 { my @z = 14; method f { EVAL q[@z] } } }
is-deeply E8.f, [14], '... an array';

class E9 { my $z = 4; if 1 { my $z = 14; method f { EVAL q[sub g { $z }; g()] } } }
is E9.f, 14, '... from a sub in the string';

class E10 { my $z = 4; if 1 { my $z = 14; method f($z) { EVAL q[$z] } } }
is E10.f(7), 7, '... but the parameter of the method is nearer';

class E11 { my $z = 4; if 1 { my $z = 14; our sub f { my $z = 8; EVAL q[$z] } } }
is E11::f(), 8, '... and so is a variable of the sub';

# An `our proto` of a block keeps its candidates.
module P1 { { our proto f(|) {*}; multi f(Int $x) { $x }; multi f(Str $x) { "s$x" } } }
is P1::f(3), 3, 'a candidate of an our proto';
is P1::f('a'), 'sa', 'another candidate of it';

module P2 { our proto f(|) {*}; { multi f(Int $x) { $x } } }
dies-ok { P2::f(3) }, 'a candidate of a block below the proto stays in the block';

# A loop over a variable of the module writes its elements.
module L1 { my $z = [1, 2]; our sub inc { for @$z { $_++ }; $z } }
L1::inc();
is-deeply L1::inc(), [3, 4], 'for @$z writes the elements';
is-deeply L1::inc(), [4, 5], '... on each call';

module L2 { my $z = [1, 2]; our sub inc { .=succ for @$z; $z } }
is-deeply L2::inc(), [2, 3], '... as a statement modifier';
