use Test;

# A method reads the variable of the file, also when `:=` gives an `our`
# variable another container after the class was declared (#26025).

plan 20;

our $z1 = 1;
class A1 {
    has $.x = $z1;
    method m { $z1 }
    submethod s { $z1 }
    method in-block { { $z1 }() }
    method mapped { (1, 2).map({ $z1 }).List }
}
role R1 { method r { $z1 } }
class B1 does R1 { }
is A1.m, 1, 'before the binding';
my $q1 = 5;
$z1 := $q1;
is A1.m, 5, 'a method';
is A1.new.x, 5, 'an attribute default';
is A1.s, 5, 'a submethod';
is A1.in-block, 5, 'a block in a method';
is-deeply A1.mapped, (5, 5), 'a .map block in a method';
is B1.r, 5, 'a method of a role';
$q1 = 6;
is A1.m, 6, 'the two variables are one container';
$z1 = 7;
is $q1, 7, 'in both directions';
is A1.m, 7, 'and the method sees it';

our $z2 = 1;
class A2 { method m { $z2++ } }
my $q2 = 5;
$z2 := $q2;
A2.m;
is $q2, 6, 'a method writes the variable bound to';

our Int $z3 = 1;
class A3 { method m { $z3 } }
my Int $q3 = 5;
$z3 := $q3;
is A3.m, 5, 'a typed variable';

our $z4 = 1;
class A4 { method m { $z4 } }
$z4 := 5;
is A4.m, 5, 'bound to a value';

our $z5 = 1;
class A5 { method m { $z5 } }
my @seen;
for 2, 3 { my $q = $_; $z5 := $q; @seen.push: A5.m }
is-deeply @seen, [2, 3], 'bound in a loop';

our $z6 = 1;
class A6 { method bind($v is rw) { $z6 := $v }; method m { $z6 } }
my $q6 = 5;
A6.bind($q6);
is A6.m, 5, 'bound in a method';
$q6 = 6;
is $z6, 6, 'which the file sees';

our $z7 = 200;
class A7 { our sub g { $z7 }; method m { $z7 } }
class B7 { BEGIN { $z7 } }
is A7::g(), 200, 'a BEGIN of a later class uses the variable: a sub';
is A7.m, 200, 'and a method';

our $z8 = 1;
class A8 { method m { $z8 } }
class B8 { BEGIN { $z8 } }
my @w8;
sub o8(|c) { @w8.push: c }
is A8.m, 1, 'with a sub after it that takes a capture';

our @z9 = 1, 2;
class A9 { method m { @z9 } }
class B9 { BEGIN { @z9 } }
is-deeply A9.m, [1, 2], 'an array';
