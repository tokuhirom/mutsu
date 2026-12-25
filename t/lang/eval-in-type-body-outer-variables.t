use Test;

# An `EVAL` that a class, role or module body runs reads and writes the
# variables around the declaration.

plan 9;

my @list = 5;
class InClass { my $own = 3; EVAL q[@list.push($own)] }
is @list, [5, 3], 'a class body with a variable of its own pushes to an outer array';

my %hash;
class ToHash { my $own = 3; EVAL q[%hash<a> = $own] }
is %hash<a>, 3, 'stores in an outer hash';

my $scalar = 1;
class ToScalar { my $own = 3; EVAL q[$scalar += $own] }
is $scalar, 4, 'and writes an outer scalar';

my $read;
class Reads { my $own = 3; $read = EVAL q[@list.elems + $own] }
is $read, 5, 'reads the array it finds there';

module InModule { my $own = 9; EVAL q[@list.push($own)] }
is @list, [5, 3, 9], 'a module body';

{
    my @inner = 1;
    class InBlock { my $own = 2; EVAL q[@inner.push($own)] }
    is @inner, [1, 2], 'a class of a block';
}

sub in-routine {
    my @inner = 1;
    my class InRoutine { my $own = 2; EVAL q[@inner.push($own)] }
    @inner
}
is in-routine(), [1, 2], 'a class of a routine';

{
    my $s = 1;
    EVAL 'my role P { $s = 5 }; my class Q does P { }';
    is $s, 5, 'a role body in an `EVAL` writes the variable of its caller';

    EVAL 'my role WithBegin { sub six { 6 }; BEGIN $s = six() }';
    is $s, 6, 'so does its `BEGIN` that calls a routine of the role';
}
