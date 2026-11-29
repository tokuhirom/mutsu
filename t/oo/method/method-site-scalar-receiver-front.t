use Test;

# A 0-arg pure built-in method on a scalar variable is answered from the
# site's memo at the front of the call site (`vm_scalar_row_front`); warm
# answers must equal the full dispatch's, and whatever the front does not own
# must still reach its handler.

plan 12;

my $s = "Rex";
my $i = -7;
my $n = 2.5e0;
my $r = 3/4;
my $b = True;
my $z = 3+4i;
my $c = 0;

$c += $s.chars for ^50;
is $c, 150, 'Str.chars accumulated on a warm site';
my $x;
$x = $s.uc for ^20;     is $x, 'REX', 'Str.uc';
$x = $i.abs for ^20;    is $x, 7, 'Int.abs';
$x = $n.floor for ^20;  is $x, 2, 'Num.floor';
$x = $r.numerator for ^20; is $x, 3, 'Rat.numerator';
$x = $b.Int for ^20;    is $x, 1, 'Bool.Int';
$x = $z.re for ^20;     is $x, 3, 'Complex.re';

# The same site sees a receiver of another shape.
my @vals = "ab", 12, "xyz", 3.5e0;
my @lens;
for ^5 { @lens = @vals.map(-> $v { my $w = $v; $w.chars }) }
is-deeply @lens, [2, 2, 3, 3], 'one site, several receiver shapes';

# An augmented method still dispatches to the user code.
use MONKEY-TYPING;
augment class Str { method shout() { self.uc ~ '!' } }
$x = $s.shout for ^20;
is $x, 'REX!', 'an augmented method';

# A row whose answer is a Failure still answers it.
my $bad = "3x";
$x = $bad.Int for ^3;
isa-ok $x, Failure, 'a failing row answers a Failure';
nok $x.so, 'and the Failure is handled by .so';

# A wrapped built-in method runs its wrapper.
my $wrapped = 0;
Str.^find_method('lc').wrap(-> $self { $wrapped++; callsame });
my $l = "ABC";
$x = $l.lc for ^5;
is ($x, $wrapped), ('abc', 5), 'a wrapped built-in runs its wrapper';
