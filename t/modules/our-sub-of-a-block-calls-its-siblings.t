use Test;

# An `our` sub of a block in a package body runs after the block has ended, and
# still calls the routines the block declares beside it.

plan 24;

module A1 { if 1 { my sub h { 5 }; our sub f { h() } } }
is A1::f(), 5, 'in an `if` block of a module';

class A2 { { my sub h { 6 }; our sub f { h() } } }
is A2::f(), 6, 'in a bare block of a class';

module A3 { { my $z = 7; my sub h { $z++ }; our sub f { h(); h(); $z } } }
is A3::f(), 9, 'the sibling closes over the variable of the block';
is A3::f(), 11, 'which both share';

module A4 { { our sub f { h() }; my sub h { 8 } } }
is A4::f(), 8, 'a sibling declared behind it';

module A5 { { my $q = 3; our sub f { h() }; my $r = 4; my sub h { $q * $r } } }
is A5::f(), 12, 'with variables of its own';

module A6 { { my sub h { 1 }; our sub f { h() } }; { my sub h { 2 }; our sub g { h() } } }
is-deeply (A6::f(), A6::g()), (1, 2), 'two blocks that declare one name';

module A7 { { my sub h($n) { $n * 2 }; our sub f($x = h(4)) { $x } } }
is A7::f(), 8, 'in the default of a parameter';

module A8 { { my sub h { 9 }; our sub f { (1, 2).map({ $_ + h() }).List } } }
is-deeply A8::f(), (10, 11), 'in a closure';

module A9 { { my sub h { 9 }; our sub f { my sub i { h() }; i() } } }
is A9::f(), 9, 'in a sub of the sub';

module B1 { { my sub h { 9 }; our sub f { &h } } }
is B1::f()(), 9, 'as a code object';

module B2 { { my sub h { 9 }; our sub f { EVAL 'h()' } } }
is B2::f(), 9, 'in the string of an EVAL';

module B3 { { my sub h($n) { $n ?? $n + h($n - 1) !! 0 }; our sub f { h(4) } } }
is B3::f(), 10, 'a sibling that calls itself';

module B4 { { my sub a { b() + 1 }; my sub b { 2 }; our sub f { a() } } }
is B4::f(), 3, 'a sibling that calls another';

module B5 { { my token t { \d+ }; our sub f($s) { so $s ~~ /^ <t> $/ } } }
is-deeply (B5::f("12"), B5::f("a")), (True, False), 'a token';

module B6 { { my regex t { \d+ }; our sub f($s) { ~($s ~~ &t) } } }
is B6::f("a12b"), '12', 'a regex as `&t`';

module B7 { { my sub h { 9 }; our &v = { h() } } }
is B7::v(), 9, 'an `our` code variable';

sub h { 'outer' }
module B8 { { my sub h { 'inner' }; our sub f { h() } } }
is B8::f(), 'inner', 'a sub of the file has the same name';
is h(), 'outer', 'and keeps its own';

module B9 { { my sub h { 9 }; our sub f { h() } }; our sub g { B9::f() } }
is B9::g(), 9, 'called by a sub of the module';

{
    my sub h { 'caller' }
    is A1::f(), 5, 'the caller has a sub of the name';
}

is (^3).map({ A1::f() }).List, (5, 5, 5), 'called again at one site';

module C1 { { my $n = 0; my sub h { ++$n }; our sub f { h() } } }
is await(start { C1::f() }), 1, 'on another thread';
is C1::f(), 2, 'with the same variable';
