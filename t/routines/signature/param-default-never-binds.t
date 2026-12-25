use v6;
use Test;

# A default no call could bind is refused at compile time wherever the
# parameter is: a method, a block, a subset the same unit declares, a constant
# (#24162).

plan 25;

sub refused(Str $code, Str $shown, Str $type) {
    throws-like $code, X::Parameter::Default::TypeCheck,
        message => "Default value '$shown' will never bind to a parameter of type $type", $code;
}

refused 'subset P1 of Int where * > 3; sub f1(P1 $y = "x") { }', 'x', 'Int';
refused 'class A2 { subset P2 of Int; method m(P2 $y = "x") { } }', 'x', 'Int';
refused 'subset P3 of Int; subset Q3 of P3; -> Q3 $x = "a" { }', 'a', 'Int';
refused 'class A4 { method m(int $y = "x") { } }', 'x', 'Int';
refused 'class A5 { method m(Int $x = Str) { } }', '(Str)', 'Int';
refused 'class A6 { method m(Str $x = <a b>) { } }', '(a b)', 'Str';
refused 'class A7 { method m(Date $x = 3) { } }', '3', 'Date';
refused 'class A8 { }; class B8 { method m(A8 $x = 3) { } }', '3', 'A8';
refused 'enum E9 <a9 b9>; class B9 { method m(E9 $x = 3) { } }', '3', 'E9';
refused 'constant K10 = "abc"; sub f10(Int $y = K10) { }', 'abc', 'Int';
refused 'constant K11 = Str; sub f11(Int $y = K11) { }', '(Str)', 'Int';
refused 'sub f12(Num $x = 3) { }', '3', 'Num';

sub accepted(Str $code) { lives-ok { $code.EVAL }, $code }

accepted 'subset P13 of Int where * > 3; sub f13(P13 $y = 2) { }';
accepted 'subset P14 of Numeric; sub f14(P14 $x = "a") { }';
accepted 'subset P15 where Int; sub f15(P15 $x = "a") { }';
accepted 'class A16 { method m(Real $x = "a") { } }';
accepted 'role R17 { }; class A17 { method m(R17 $x = 3) { } }';
accepted 'class A18 { method m(Cool $x = Nil) { } }';
accepted 'class A19 { method m(List $x = Array) { } }';
accepted 'class A20 { method m(Int $x = UInt) { } }';
accepted 'enum E21 <a21 b21>; class A21 { method m(Int $x = a21) { } }';
accepted 'constant K22 = 3; class A22 { method m(Int $y = K22) { } }';
accepted 'class A23 { method m(Str(Int) $x = 3) { } }';
accepted 'my $k = 3; class A24 { method m(Str $y = $k) { } }';
accepted 'my subset P25 of Int; { my subset P25 of Str; class A25 { method m(P25 $x = "a") { } } }';
