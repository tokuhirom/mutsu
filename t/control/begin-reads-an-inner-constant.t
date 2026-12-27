use Test;

# A BEGIN, INIT or CHECK reads the constant of the scope it is written in, and
# not one of the same name further out.


constant $e = "outer";
constant c = "outer";
constant e = "outer e";

sub block-value { my constant $e = "inner"; my $x = BEGIN { $e }; $x }
is block-value(), "inner", 'the value of a BEGIN block';

if 1 {
    my constant $e = "inner";
    is (BEGIN { $e }), "inner", 'in a block of the program';
}

sub interpolated { my constant $e = "inner"; "{BEGIN $e}" ~ BEGIN $e }
is interpolated(), "innerinner", 'in a string';

sub closure { my constant $z = "inner"; my $x = BEGIN { sub { $z } }; $x() }
is closure(), "inner", 'a closure the BEGIN makes';

sub array-element { my constant @z = 1, 2, 3; my $x = BEGIN { @z[1] }; $x }
is array-element(), 2, 'an array constant';

sub hash-value { my constant %z = a => 3; my $x = BEGIN { %z<a> }; $x }
is hash-value(), 3, 'a hash constant';

sub evaluated { my constant $z = "inner"; my $x = BEGIN { EVAL q[$z] }; $x }
is evaluated(), "inner", 'an EVAL in the BEGIN';

sub of-another { my constant $z = 4; my constant $y = $z + 1; my $x = BEGIN $y; $x }
is of-another(), 5, 'a constant computed from another';

sub term-of-scalar { my constant $z = 4; my constant y = $z + 1; my $x = BEGIN { y + $z }; $x }
is term-of-scalar(), 9, 'a term constant computed from one with a sigil';

sub same-object { my constant $z = [1, 2]; my $x = BEGIN $z; $x === $z }
ok same-object(), 'a constant that holds a container is the same object';

sub typed { my Int constant $z = 4; my $x = BEGIN $z; $x }
is typed(), 4, 'a typed constant';

class K {
    my constant $z = 4;
    has $.x = BEGIN $z;
    method m { BEGIN $z }
}
is K.new.x, 4, 'the default of an attribute of a class';
is K.m, 4, 'a method of a class';

role R { my constant $z = 4; method m { BEGIN $z } }
class C does R { }
is C.m, 4, 'a method of a role';

sub with-parameter($p) { my constant $z = 4; my $x = BEGIN { $p // $z }; $x }
is with-parameter(3), 4, 'beside a parameter, which has no value yet';

sub at-init { my constant $z = 4; my $x = INIT $z; $x }
is at-init(), 4, 'INIT';

sub at-check { my constant $z = 4; my $x = CHECK $z; $x }
is at-check(), 4, 'CHECK';

sub term-at-init { my constant c = "inner"; my $x = INIT c; $x }
is term-at-init(), "inner", 'INIT and a term constant';

sub core-name { my constant e = "inner"; my $x = BEGIN e; $x }
is core-name(), "inner", 'a constant spelled like a core term';
is (BEGIN e), "outer e", 'and one of the program';

my $seen;
BEGIN $seen = e;
BEGIN is $seen, "outer e", 'in a BEGIN statement';

done-testing;
