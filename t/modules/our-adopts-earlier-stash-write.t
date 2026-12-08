use v6;
use Test;

# A package variable has one stash entry, whichever spelling writes it: a
# value stored through `GLOBAL::<$x>`, `$GLOBAL::x`, `$OUR::x` or `Pkg::<$x>`
# before the `our $x` declaration is what the declared variable holds, and
# a write through the variable is what those spellings read back (#20416).
# Every expectation is what rakudo prints.

plan 9;

GLOBAL::<$a> = 1;
our $a;
is $a, 1, 'GLOBAL::<$a> stored before our $a';

$GLOBAL::b = 2;
our $b;
is $b, 2, '$GLOBAL::b stored before our $b';
$b = 5;
is $GLOBAL::b, 5, 'a write through our $b is the qualified spelling';
is GLOBAL::<$b>, 5, '... and the stash entry';

$OUR::c = 3;
our $c;
is $c, 3, '$OUR::c stored before our $c';

BEGIN { GLOBAL::<$d> = 4 }
our $d;
is $d, 4, 'a BEGIN stash write before our $d';

package P { }
P::<$w> = 6;
is $P::w, 6, 'P::<$w> is $P::w';
package P {
    our $w;
    is $w, 6, '... and the package our $w';
}

my $r = (P::<$n> = 7);
is $r, 7, 'a stash write gives its value';
