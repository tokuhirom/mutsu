use v6;
use Test;

# The body of a role runs for each type it is composed into, and what it
# declares belongs to that composition (#24528).

plan 18;

is do { role R1 { my $v = 1; sub g { $v++ }; method m { sub h { g() }; &h } }; class A1 does R1 { }; class B1 does R1 { }; my &a = A1.m; my &b = B1.m; (a(), b(), a()).join },
    "112", 'a sub of a role method, taken as &h, keeps the composition';

is do { role R2 { my $v = 1; sub g { $v++ }; method m { sub h { g() }; &h }; method n(&c) { c() } }; class A2 does R2 { }; class B2 does R2 { }; my &a = A2.m; my &b = B2.m; (B2.n(&a), A2.n(&b), B2.n(&a), a()).join },
    "1123", '... also when a method of the other class calls it';

is do { role R3 { my $v = 1; sub g { $v++ }; method m { sub h { g() }; my %x = c => &h; %x } }; class A3 does R3 { }; class B3 does R3 { }; my $a = A3.m; my $b = B3.m; ($a<c>(), $b<c>(), $a<c>()).join },
    "112", '... and from a hash';

is do { role R4 { my $v = 1; sub g { $v++ }; method m { my $k = 0; sub h { $k++; g() ~ $k }; &h } }; class A4 does R4 { }; class B4 does R4 { }; my &a = A4.m; my &b = B4.m; (a(), b(), a()).join(',') },
    "11,11,22", '... and with variables of the method';

is do { role R5 { my $v = 1; sub g($) { $v++ }; method m { sub h($x) { g($x) }; (1,2).map(&h).join } }; class A5 does R5 { }; class B5 does R5 { }; (A5.m, B5.m, A5.m).join(' ') },
    "12 12 34", '... and as the block of a map';

is do { role R6 { my $v = 1; sub g { $v++ }; method m { sub h { g() }; &h } }; my &a = (1 but R6).m; my &b = ('x' but R6).m; (a(), b(), a()).join },
    "112", '... of a role mixed into values';

is do { role R7 { my $v = 1; method m { $v++ } }; my $a = 1 but R7; my $b = 'x' but R7; my $c = 2 but R7; ($a.m, $b.m, $a.m, $c.m).join },
    "1123", 'each mixin type has its own variables of the body';

is do { my $q = 5; role R8 { has $.n = $q }; sub f { my $q = 4; (1 but R8).n }; f() },
    5, 'an attribute default reads the variable around the role';

is do { my $q = 5; role R9 { has $.n = $q }; my $r; { my $q = 4; $r = (1 but R9).n }; $r },
    5, '... in a block too';

is do { my @q = 5, 6; role R10 { has @.n = @q }; sub f { my @q = 4; (1 but R10).n }; f().join(',') },
    "5,6", '... an array';

is do { my $q = 5; role R11 { has $.n = $q++ }; sub f { my $q = 4; 1 but R11; (1 but R11).n; $q }; f() ~ $q },
    "47", '... and writes it';

is do { my $q = 5; role R12 { my $q = 9; has $.n = $q }; sub f { my $q = 4; (1 but R12).n }; f() },
    9, '... unless the body declares one';

is do { my $q = 5; role R13[$q = 8] { has $.n = $q }; sub f { my $q = 4; (1 but R13).n ~ (1 but R13[7]).n }; f() },
    "87", '... or the role has a parameter of that name';

is do { sub h { 5 }; role R14 { has $.n = h() }; sub f { my sub h { 4 }; (1 but R14).n }; f() },
    5, 'a routine around the role is found the same way';

is do { role R15[$t = 2] { my $q = $t ~ 'z'; method n { $q } }; (1 but R15).n ~ (1 but R15[3]).n },
    "2z3z", 'the body reads the default of a parameter';

is do { role R16[:$t = 2] { my $q = $t ~ 'z'; method n { $q } }; (1 but R16).n ~ (1 but R16[:t(3)]).n },
    "2z3z", '... of a named one';

is do { role R17[::T = Int] { my $q = T.^name; method n { $q } }; (1 but R17).n ~ (1 but R17[Str]).n },
    "IntStr", '... of a type';

is do { role R18[$a = 1, $b = $a + 1] { my $s = "$a-$b"; method n { $s } }; (1 but R18).n },
    "1-2", '... which a later default uses';
