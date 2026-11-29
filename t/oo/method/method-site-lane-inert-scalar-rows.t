use Test;

# A pure built-in method on an inert scalar receiver is answered by its row
# directly from the method-site lane (`invoke_on_inert_scalar`); every answer
# must equal the general dispatch's, on warm sites in a loop.

plan 10;

sub warm(&f) { my $r; $r = f() for ^20; $r }

my $s = "Rex";
my $crlf = "a\r\nb";
my $i = -7;
my $n = 2.5e0;
my $r = 3/4;
my $b = True;
my $z = 3+4i;

is warm({ $s.chars }), 3, 'Str.chars';
is warm({ $crlf.chars }), 3, 'Str.chars with CRLF';
is warm({ $s.uc }), 'REX', 'Str.uc';
is warm({ $i.abs }), 7, 'Int.abs';
is warm({ $n.floor }), 2, 'Num.floor';
is warm({ $r.numerator }), 3, 'Rat.numerator';
is warm({ $b.Int }), 1, 'Bool.Int';
is warm({ $z.re }), 3, 'Complex.re';

my $c = 0;
for ^100 { $c += $s.chars }
is $c, 300, 'accumulated in a loop';

use MONKEY-TYPING;
augment class Str { method shout() { self.uc ~ '!' } }
is warm({ $s.shout }), 'REX!', 'an augmented method still dispatches';
