use Test;

# `OUTER::` reaches a variable its scope declares further down: the variable is in
# the pad from the start of the scope (#23567).

plan 31;

sub row(&code) { (try code().raku) // $!.message }

is row({ sub f { OUTER::<$d> = 5 }; f; my $d; $d }), '5',
    'sub f { OUTER::<$d> = 5 }; f; my $d; $d';
is row({ { OUTER::<$d> = 5 }; my $d; $d }), '5',
    '{ OUTER::<$d> = 5 }; my $d; $d';
is row({ { my $k = '$d'; OUTER::{$k} = 5 }; my $d; $d }), '5',
    '{ my $k = \'$d\'; OUTER::{$k} = 5 }; my $d; $d';
is row({ my $r; { $r = OUTER::<$d>.raku }; my $d = 5; $r }), '"Any"',
    'my $r; { $r = OUTER::<$d>.raku }; my $d = 5; $r';
is row({ my $r; { $r = OUTER::<$d>.raku }; my Int $d = 5; $r }), '"Int"',
    'my $r; { $r = OUTER::<$d>.raku }; my Int $d = 5; $r';
is row({ my $r; { $r = OUTER::<@d>.raku }; my @d = 5; $r }), '"[]"',
    'my $r; { $r = OUTER::<@d>.raku }; my @d = 5; $r';
is row({ { OUTER::<@d>.push: 5 }; my @d; @d }), '[5]',
    '{ OUTER::<@d>.push: 5 }; my @d; @d';
is row({ { OUTER::<$d> = 5 }; my $d = 7; $d }), '7',
    '{ OUTER::<$d> = 5 }; my $d = 7; $d';
is row({ { OUTER::<$d> = 5 }; my Int $d; $d }), '5',
    '{ OUTER::<$d> = 5 }; my Int $d; $d';
is row({ { $::('OUTER::d') = 5 }; my $d; $d }), '5',
    '{ $::(\'OUTER::d\') = 5 }; my $d; $d';
is row({ sub f { $::('d') = 5 }; f; my $d; $d }), '5',
    'sub f { $::(\'d\') = 5 }; f; my $d; $d';
is row({ MY::<$d> = 5; my $d; $d }), '5',
    'MY::<$d> = 5; my $d; $d';
is row({ my $r; $r = MY::<$d>.raku; my $d = 3; $r }), '"Any"',
    'my $r; $r = MY::<$d>.raku; my $d = 3; $r';
is row({ $::('nosuch') = 5 }), 'No such symbol \'\'',
    '$::(\'nosuch\') = 5';
is row({ my $x=0; my $y=2; sub s($z is rw) { $z = 9 }; s($x || $y); ($x,$y) }), '(0, 9)',
    'my $x=0; my $y=2; sub s($z is rw) { $z = 9 }; s($x || $y); ($x,$y)';
is row({ my @r; my @c; for 1..3 { my $s = $_; { OUTER::<$d> = $s }; my $d; @c.push: { $d++ } }; .() for @c; @r = @c.map(*.()); @r }), 'No such method \'CALL-ME\' for invocant of type \'Whatever\'',
    'my @r; my @c; for 1..3 { my $s = $_; { OUTER::<$d> = $s }; my $d; @c.push: { $d++ } }; .() for @c; @r = @c.map(*.()); @r';
is row({ my @c; for 1..3 { { OUTER::<@d>.push: 7 }; my @d; @d.push: $_; @c.push: @d }; @c }), '[[7, 1], [7, 2], [7, 3]]',
    'my @c; for 1..3 { { OUTER::<@d>.push: 7 }; my @d; @d.push: $_; @c.push: @d }; @c';
is row({ my $r; { { OUTER::<$d> = 5 }; my $d = 3; { $r = OUTER::<$d> } }; $r }), '3',
    'my $r; { { OUTER::<$d> = 5 }; my $d = 3; { $r = OUTER::<$d> } }; $r';
is row({ sub g($n) { { OUTER::<$d> = $n }; g($n-1) if $n; my $d; $d }; g(3) }), '3',
    'sub g($n) { { OUTER::<$d> = $n }; g($n-1) if $n; my $d; $d }; g(3)';
is row({ my $r; { { OUTER::<$d> = 5 }; my Str $d; $r = $d }; $r }), 'Type check failed in assignment to $d; expected Str but got Int (5)',
    'my $r; { { OUTER::<$d> = 5 }; my Str $d; $r = $d }; $r';
is row({ my $r; { { OUTER::<%d><a> = 5 }; my %d; $r = %d }; $r }), '${:a(5)}',
    'my $r; { { OUTER::<%d><a> = 5 }; my %d; $r = %d }; $r';
is row({ my $r; { { OUTER::<@d> = 1,2 }; my @d = 3,4; $r = @d }; $r }), '$[3, 4]',
    'my $r; { { OUTER::<@d> = 1,2 }; my @d = 3,4; $r = @d }; $r';
is row({ my $r; { { OUTER::<$d> = Str }; my $d; $r = $d }; $r }), 'Str',
    'my $r; { { OUTER::<$d> = Str }; my $d; $r = $d }; $r';
is row({ my $r; { { OUTER::<$d> = Nil }; my $d; $r = $d }; $r }), 'Any',
    'my $r; { { OUTER::<$d> = Nil }; my $d; $r = $d }; $r';
is row({ my $r; { { OUTER::<$d> = 4 }; my $d is default(7); $r = $d }; $r }), '4',
    'my $r; { { OUTER::<$d> = 4 }; my $d is default(7); $r = $d }; $r';
is row({ my $r; { { my $q = OUTER::<$d> }; my $d is default(7); $r = $d }; $r }), '7',
    'my $r; { { my $q = OUTER::<$d> }; my $d is default(7); $r = $d }; $r';
is row({ my $r; { my $d; { if 1 { OUTER::<$d> = 5 } };  $r = $d }; $r }), 'Cannot modify an immutable Nil value',
    'my $r; { my $d; { if 1 { OUTER::<$d> = 5 } };  $r = $d }; $r';
is row({ my $r; { { if 1 { OUTER::OUTER::<$d> = 5 } }; my $d;  $r = $d }; $r }), '5',
    'my $r; { { if 1 { OUTER::OUTER::<$d> = 5 } }; my $d;  $r = $d }; $r';
is row({ my $r; { { OUTER::<$d> = $_ for 5,6 }; my $d;  $r = $d }; $r }), 'Cannot modify an immutable Nil value',
    'my $r; { { OUTER::<$d> = $_ for 5,6 }; my $d;  $r = $d }; $r';

# A sibling block's variable of the same name is another one.
{
    { my $d = 1; my sub f { OUTER::<$d> = 5 }; f }
    { my sub f { OUTER::<$d> = 6 }; f; my $d; is $d, 6, 'after a sibling block with the name' }
}
{
    { my $d = 1 }
    {
        my sub f { OUTER::<$d> = "x" }
        my Int $d = 1;
        throws-like { f }, X::TypeCheck::Assignment, 'the declared type is checked after a sibling block';
    }
}
