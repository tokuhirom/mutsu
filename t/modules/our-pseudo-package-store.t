use Test;

# `OUR::<$x> = v` and `$OUR::x = v` store in the running package, with or
# without an `our $x` (#24462).

plan 17;

OUR::<$a1> = 7;
is OUR::<$a1>, 7, 'OUR::<$x> is read back';
is $OUR::a1, 7, 'as $OUR::x';
is $GLOBAL::a1, 7, 'as $GLOBAL::x';

$OUR::a2 = 8;
is GLOBAL::<$a2>, 8, '$OUR::x = v is in GLOBAL';
ok OUR::<$a2>:exists, 'and exists';

OUR::<$a3> = 9;
our $a3;
is $a3, 9, 'a later `our $x` finds the value';

package P { OUR::<$b> = 1; $OUR::c = 2; our sub b { $OUR::b } }
is $P::b, 1, 'inside a package it is that of the package';
is $P::c, 2, 'in both spellings';
is P::b(), 1, 'a routine of the package reads it';
nok OUR::<$b>:exists, 'the outer package has none';

sub f { OUR::<$d> = 3 }
f;
is OUR::<$d>, 3, 'an assignment in a routine';

{
    my $a4 = 1;
    $OUR::a4 = 2;
    is $a4, 1, 'a lexical of that name is another variable';
    is $OUR::a4, 2, 'than the one of the package';
}

$OUR::a1 += 3;
is $GLOBAL::a1, 10, 'a compound assignment';
$OUR::a1++;
is $GLOBAL::a1, 11, 'an increment';

OUR::<@l> = 7, 8;
is OUR::<@l>.raku, '$(7, 8)', 'a list is assigned as an item';

package Q { @OUR::l = 1, 2 }
package R { @OUR::l = 3, 4 }
is @Q::l.raku ~ @R::l.raku, '$(1, 2)$(3, 4)', 'two packages keep their own';
