use Test;

# A type and a `$`-scalar of one package body may share a name (#24180).

plan 21;

class A1 { my $Local = "scalar"; my class Local { }; method m { $Local ~ Local.^name } }
is A1.m, 'scalarA1::Local', 'a class after the scalar';

class A2 { my class Local { }; my $Local = "scalar"; method m { $Local } }
is A2.m, 'scalar', 'a class before the scalar';

class A3 { my $Local = "scalar"; class Local { }; method m { $Local ~ Local.^name } }
is A3.m, 'scalarA3::Local', 'an `our` class';

class A4 { my $E = "scalar"; my enum E <a b>; method m { $E ~ E.^name ~ b.raku } }
is A4.m, 'scalarEE::b', 'an enum';

class A5 { my $S = "scalar"; my subset S of Int; method m { $S ~ S.^name ~ (1 ~~ S) } }
is A5.m, 'scalarA5::STrue', 'a subset';

class A6 { my $R = 1; my role R { method k { 5 } }; method m { $R ~ R.^name ~ R.new.k } }
is A6.m, '1A6::R5', 'a role';

class A7 { my $Local = 1; my class Local { }; method m { $Local++; $Local += 2; $Local } }
is A7.m, 4, 'a method writes the scalar';
is A7.m, 7, 'and it keeps the value';

class A8 { my $Local = 1; my class Local { }; $Local = 2; method m { $Local.raku ~ Local.raku } }
is A8.m, '2A8::Local', 'a later statement of the body assigns it';

class A9 { my $Local; my class Local { }; method m { $Local.raku ~ Local.raku } }
is A9.m, 'AnyA9::Local', 'a scalar that holds a type object';

class B1 { my $Local = 1; my class Local { }; method m { (1, 2).map({ $Local + $_ }).join(',') } }
is B1.m, '2,3', 'read in a closure';

class B2 { my $Local = 1; my class Local { }; method m { EVAL q[$Local] } }
is B2.m, 1, 'read in an EVAL';

class B3 { my $Local = 3; my class Local { method k { $Local++ } }; method m { Local.k; Local.new.k; $Local } }
is B3.m, 5, 'a method of the type itself writes the scalar';
is B3.m, 7, 'and shares it with the outer class';

role R0 { }
class B4 does R0 { my $Local = 3; my class Local { method k { $Local++ } }; method m { Local.k; $Local } }
is B4.m, 4, 'in a class that does a role';

class B5 { my $Local = 1; class In { my class Local { }; method m { $Local.raku ~ Local.raku } }; method m { In.m } }
is B5.m, '1B5::In::Local', 'the type in a nested class, the scalar around it';

module M1 { my $Local = "scalar"; my class Local { }; our sub f { $Local ~ Local.^name } }
is M1::f(), 'scalarM1::Local', 'in a module';

module M2 { my $Local = 1; class Local { }; our sub f { ++$Local } }
is M2::f(), 2, 'a sub of a module writes the scalar';
is M2::f(), 3, 'and it keeps the value';

module M3 { my $Sub = 1; my subset Sub of Int; our sub f { $Sub.raku ~ (1 ~~ Sub) } }
is M3::f(), '1True', 'a subset in a module';

module M4 { my $En = 1; my enum En <c d>; our sub f { $En.raku } }
is M4::f(), '1', 'an enum in a module';
