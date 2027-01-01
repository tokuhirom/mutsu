# A `has` in a block of a class body: the class has the attribute whether the
# block runs or not, and its default reads the variables of the block.
use Test;
plan 33;

class A1 { { my $v = 3; has $.a = $v; method m { 5 } } }
is A1.new.m, 5, 'a method beside it';
is A1.new.a, 3, 'a variable of a bare block';

class A2 { if 1 { my $v = 3; has $.a = $v } }
is A2.new.a, 3, 'a variable of an `if` block';

class A3 { for 1..2 -> $i { has $.a = $i if $i == 1 } }
is A3.new.a, 2, 'the parameter of a loop, as the last round left it';

my $v4 = 9;
class A4 { { my $v4 = 3; has $.a = $v4 } }
is A4.new.a, 3, 'the block hides a variable of the file';

class A5 { { my $v = 3; has $.a = { $v }(); has @.b = $v, 1; has %.h = :x($v) } }
is A5.new.a, 3, 'through a closure';
is-deeply A5.new.b, [3, 1], 'an array attribute';
is-deeply A5.new.h, %(x => 3), 'a hash attribute';

class A6 { { my ($x, $y) = 1, 2; has $.a = $x + $y } }
is A6.new.a, 3, 'variables declared in a list';

class A7 { { constant k7 = 7; has $.a = k7 } }
is A7.new.a, 7, 'a constant';

class A8 { { my $v = 3; has $.a = $v; $v = 4 } }
is A8.new.a, 4, 'the variable, not its value at the declaration';

class A9 { { my $v = 3; has $.a = $v; { my $w = 8; has $.b = $w + $v } } }
is A9.new.a, 3, 'two levels: outer';
is A9.new.b, 11, 'two levels: inner';

class A10 { { my $v = 3; has $.a = $v; BEGIN 1 } }
is A10.new.a, 3, 'beside a BEGIN';

class A11 { { my $n = 0; has $.a = ++$n; method c { $n } } }
A11.new;
is A11.new.a, 2, 'the default writes the variable';
is A11.c, 2, 'and a method reads it';

class A12 { { my $v = 3; has Int $.a = $v; has Str $.b = "x$v" } }
is A12.new.a, 3, 'a typed attribute';
is A12.new.b, 'x3', 'an interpolated one';
is A12.new(a => 9).a, 9, 'an argument wins';

class A13 { { my $v = 's'; has Int $.a = $v } }
throws-like { A13.new }, X::TypeCheck, 'the default is checked against the type';

class A14 { { my $v = 3; has $!a = $v; method m { $!a } } }
is A14.new.m, 3, 'a private attribute';

class A15 { { my $v = 3; has $.a = $v } }
class B15 is A15 { }
is B15.new.a, 3, 'through a subclass';

class A16 { my $v = 2; { has $.a = $v } }
is A16.new.a, 2, 'a variable of the class body';

class A17 { { my \v = 3; has $.a = v } }
is A17.new.a, 3, 'a sigilless variable';

class A18 { { my class K { method x { 6 } }; has $.a = K.x } }
is A18.new.a, 6, 'a class of the block';

is EVAL(q[class A19 { { my $v = 3; has $.a = $v; method m { $v } } }; A19.new.a]), 3, 'in an EVAL';

{
    class A20 { { my $v = 3; has $.a = $v } }
    is A20.new.a, 3, 'a class in a block';
}

if False { class A21 { { my $v = 3; has $.a = $v } } }
lives-ok { A21.new }, 'a class whose body never runs';

class A22 { { sub f { 4 }; has $.a = f(); method m { 5 } } }
is A22.new.m, 5, 'a default that calls a sub of the block: the class works';
is A22.new.a, 4, 'and the default calls it';

class A23 { { my $n = 1; sub g { $n++ }; has $.a = &g() } }
A23.new;
is A23.new.a, 2, 'a sub that steps a variable of the block';

class A24 { { multi sub h(Int) { 1 }; multi sub h(Str) { 2 }; has $.a = h('x') } }
is A24.new.a, 2, 'a multi of the block';

class O25 { class A25 { { my $v = 3; has $.a = $v } } }
is O25::A25.new.a, 3, 'a class in a class';
