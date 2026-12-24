use Test;

# An `if`/`unless`/`with`/`while`/`until` statement modifier is no block: `OUTER::`
# under it is the enclosing block's `OUTER::` (#23597). A `for` modifier is one.
# The value of a tail `$OUTER::d = 8` is what was assigned.

plan 36;

sub row(&code) { (try code().raku) // $!.message }

is row({ my $d=3; my $r; { $r = OUTER::<$d> if 1 }; $r }), '3',
    'my $d=3; my $r; { $r = OUTER::<$d> if 1 }; $r';
is row({ my $d=3; my $r; { $r = $OUTER::d if 1 }; $r }), '3',
    'my $d=3; my $r; { $r = $OUTER::d if 1 }; $r';
is row({ my $d=3; { $OUTER::d = 5 if 1 }; $d }), '5',
    'my $d=3; { $OUTER::d = 5 if 1 }; $d';
is row({ my $d=3; { OUTER::<$d>++ if 1 }; $d }), '4',
    'my $d=3; { OUTER::<$d>++ if 1 }; $d';
is row({ my $d=3; { OUTER::<$d> = 5 for 1 }; $d }), 'Cannot modify an immutable Nil value',
    'my $d=3; { OUTER::<$d> = 5 for 1 }; $d';
is row({ my $d=3; { OUTER::<$d> = 5 while $d == 3 }; $d }), '5',
    'my $d=3; { OUTER::<$d> = 5 while $d == 3 }; $d';
is row({ my $d=3; { OUTER::<$d> = 5 given 1 }; $d }), '5',
    'my $d=3; { OUTER::<$d> = 5 given 1 }; $d';
is row({ my $d=3; { OUTER::<$d> = 5 with 1 }; $d }), '5',
    'my $d=3; { OUTER::<$d> = 5 with 1 }; $d';
is row({ my $d=3; { $OUTER::d = 5 unless 0 }; $d }), '5',
    'my $d=3; { $OUTER::d = 5 unless 0 }; $d';
is row({ my $d=3; { $OUTER::d = 5 if 0; $OUTER::d++ if $d == 3 }; $d }), '4',
    'my $d=3; { $OUTER::d = 5 if 0; $OUTER::d++ if $d == 3 }; $d';
is row({ my $d=3; { $OUTER::d++ until $d > 7 }; $d }), '8',
    'my $d=3; { $OUTER::d++ until $d > 7 }; $d';
is row({ my $d=3; my $r; { my $d = 1; $r = $OUTER::d if $d; }; $r }), '3',
    'my $d=3; my $r; { my $d = 1; $r = $OUTER::d if $d; }; $r';
is row({ my $r; { (my $z = 4) if 1; $r = $z }; $r }), '4',
    'my $r; { (my $z = 4) if 1; $r = $z }; $r';
is row({ my $r; { my $z = 4 if 1; $r = $z }; $r }), '4',
    'my $r; { my $z = 4 if 1; $r = $z }; $r';
is row({ my $r; { my $i = 0; (my $z = $i) while $i++ < 3; $r = $z }; $r }), '3',
    'my $r; { my $i = 0; (my $z = $i) while $i++ < 3; $r = $z }; $r';
is row({ my $d=3; my $r; { { $r = $OUTER::OUTER::d if 1 } }; $r }), '3',
    'my $d=3; my $r; { { $r = $OUTER::OUTER::d if 1 } }; $r';
is row({ my $r = 0; my @c; { @c.push({ $r += $_ }) if 1 }; @c[0](4); $r }), '4',
    'my $r = 0; my @c; { @c.push({ $r += $_ }) if 1 }; @c[0](4); $r';
is row({ my $d=3; my $r; sub f { $r = $OUTER::d if 1 }; f; $r }), '3',
    'my $d=3; my $r; sub f { $r = $OUTER::d if 1 }; f; $r';
is row({ my $d=3; my $r; { $r = $CALLER::d if 1 }; $r }), 'Cannot access \'$d\' through CALLER, because it is not declared as dynamic',
    'my $d=3; my $r; { $r = $CALLER::d if 1 }; $r';
is row({ my $d=3; { MY::<$d> = 5 if 1 }; $d }), 'Cannot modify an immutable Nil value',
    'my $d=3; { MY::<$d> = 5 if 1 }; $d';
is row({ my $d=3; my $t=1; sub f { $OUTER::d if $t }; f }), '3',
    'my $d=3; my $t=1; sub f { $OUTER::d if $t }; f';
is row({ my $d=3; my $t=1; sub f { $OUTER::d with $t }; f }), '3',
    'my $d=3; my $t=1; sub f { $OUTER::d with $t }; f';
is row({ my $d=3; my $t=1; sub f { $OUTER::d unless !$t }; f }), '3',
    'my $d=3; my $t=1; sub f { $OUTER::d unless !$t }; f';
is row({ my $d=3; my $t=1; sub f { $OUTER::d if !$t }; f }), 'Empty',
    'my $d=3; my $t=1; sub f { $OUTER::d if !$t }; f';
is row({ my $d=3; my $t=1; my &f = { $OUTER::d = 8 if $t }; (f(), $d) }), '(8, 8)',
    'my $d=3; my $t=1; my &f = { $OUTER::d = 8 if $t }; (f(), $d)';
is row({ my $d=3; my $t=1; my &f = { my $q = $OUTER::d if $t }; f() }), '3',
    'my $d=3; my $t=1; my &f = { my $q = $OUTER::d if $t }; f()';
is row({ my $d=3; my $t=1; my &f = { do { $OUTER::OUTER::d if $t } }; f() }), '3',
    'my $d=3; my $t=1; my &f = { do { $OUTER::OUTER::d if $t } }; f()';
is row({ my $d=3; my &f = { $OUTER::d = 8 }; (f(), $d) }), '(8, 8)',
    'my $d=3; my &f = { $OUTER::d = 8 }; (f(), $d)';
is row({ my @d=3; my &f = { @OUTER::d = 8, 9 }; (f(), @d) }), '([8, 9], [8, 9])',
    'my @d=3; my &f = { @OUTER::d = 8, 9 }; (f(), @d)';
is row({ my %d; my &f = { %OUTER::d = a => 1 }; (f(), %d) }), '({:a(1)}, {:a(1)})',
    'my %d; my &f = { %OUTER::d = a => 1 }; (f(), %d)';
is row({ my $d=3; sub f { $OUTER::d = 8 }; (f(), $d) }), '(8, 8)',
    'my $d=3; sub f { $OUTER::d = 8 }; (f(), $d)';
is row({ my $d=3; my &f = { $OUTERS::d = 8 }; (f(), $d) }), '(8, 8)',
    'my $d=3; my &f = { $OUTERS::d = 8 }; (f(), $d)';
is row({ my $d=3; my $x = do { $OUTER::d = 8 }; ($x, $d) }), '(8, 8)',
    'my $d=3; my $x = do { $OUTER::d = 8 }; ($x, $d)';
is row({ my $d=3; my $x = do { $OUTER::d += 8 }; ($x, $d) }), '(11, 11)',
    'my $d=3; my $x = do { $OUTER::d += 8 }; ($x, $d)';
is row({ my $d=3; my $x = do given 1 { $OUTER::d = 8 }; ($x, $d) }), '(8, 8)',
    'my $d=3; my $x = do given 1 { $OUTER::d = 8 }; ($x, $d)';
is row({ my $d is dynamic =3; sub f { $CALLER::d = 8 }; (f(), $d) }), '(8, 8)',
    'my $d is dynamic =3; sub f { $CALLER::d = 8 }; (f(), $d)';
