use Test;

# `($x ^^ $y) = 9`, `($x or $y) = 9` and a nested conditional assign to the operand
# they answer, and an `is rw` parameter receives it (#23567).

plan 14;

sub row(&code) { (try code().raku) // $!.message }

is row({ my $x=0; my $y=2; sub s($z is rw) { $z = 9 }; s($x ^^ $y); ($x,$y) }), '(0, 9)',
    'my $x=0; my $y=2; sub s($z is rw) { $z = 9 }; s($x ^^ $y); ($x,$y)';
is row({ my $x=1; my $y=0; sub s($z is rw) { $z = 9 }; s($x ^^ $y); ($x,$y) }), '(9, 0)',
    'my $x=1; my $y=0; sub s($z is rw) { $z = 9 }; s($x ^^ $y); ($x,$y)';
is row({ my $x=0; my $y=0; my $w=3; sub s($z is rw) { $z = 9 }; s($x ^^ $y ^^ $w); ($x,$y,$w) }), '(0, 0, 9)',
    'my $x=0; my $y=0; my $w=3; sub s($z is rw) { $z = 9 }; s($x ^^ $y ^^ $w); ($x,$y,$w)';
is row({ my $x=0; my $y=2; ($x ^^ $y) = 9; ($x,$y) }), '(0, 9)',
    'my $x=0; my $y=2; ($x ^^ $y) = 9; ($x,$y)';
is row({ my $x=0; my $y=2; ($x or $y) = 9; ($x,$y) }), '(0, 9)',
    'my $x=0; my $y=2; ($x or $y) = 9; ($x,$y)';
is row({ my $x=1; my $y=2; ($x and $y) = 9; ($x,$y) }), '(1, 9)',
    'my $x=1; my $y=2; ($x and $y) = 9; ($x,$y)';
is row({ my $x=1; my $y=0; ($x ^^ $y) = 9; ($x,$y) }), '(9, 0)',
    'my $x=1; my $y=0; ($x ^^ $y) = 9; ($x,$y)';
is row({ my $x=1; my $y=3; ($x ^^ $y) = 9; ($x,$y) }), 'Cannot modify an immutable Nil value',
    'my $x=1; my $y=3; ($x ^^ $y) = 9; ($x,$y)';
is row({ my $x=0; my $y=0; ($x ^^ $y) = 9; ($x,$y) }), '(0, 9)',
    'my $x=0; my $y=0; ($x ^^ $y) = 9; ($x,$y)';
is row({ my $x=0; my $y=0; my $z=4; ($x ^^ $y ^^ $z) = 9; ($x,$y,$z) }), '(0, 0, 9)',
    'my $x=0; my $y=0; my $z=4; ($x ^^ $y ^^ $z) = 9; ($x,$y,$z)';
is row({ my $r; { { 1 and OUTER::<$d> = 5 }; my $d; $r = $d }; $r }), '5',
    'my $r; { { 1 and OUTER::<$d> = 5 }; my $d; $r = $d }; $r';
is row({ my $a=1; my $b=2; (1 ?? (0 ?? 9 !! $a) !! $b) = 7; ($a,$b) }), '(7, 2)',
    'my $a=1; my $b=2; (1 ?? (0 ?? 9 !! $a) !! $b) = 7; ($a,$b)';
is row({ my $a=1; my $b=2; (0 ?? (0 ?? 9 !! $a) !! $b) = 7; ($a,$b) }), '(1, 7)',
    'my $a=1; my $b=2; (0 ?? (0 ?? 9 !! $a) !! $b) = 7; ($a,$b)';
is row({ my $a=1; (1 ?? Nil !! $a) = 7; $a }), 'Cannot modify an immutable Nil value',
    'my $a=1; (1 ?? Nil !! $a) = 7; $a';
