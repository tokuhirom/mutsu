use Test;

# A 0-arg pure built-in method on a scalar that an inline expression produced
# (`$d.bark().chars`, a plain `CallMethod`) is answered from the site's memo
# at the front of the call site (`vm_scalar_row_front`); warm answers must
# equal the full dispatch's, and whatever the front does not own must still
# reach its handler.

plan 13;

class Dog {
    method bark() { "Woof!" }
    method legs() { -4 }
    method weight() { 2.5e0 }
    method ratio() { 3/4 }
    method good() { True }
    method z() { 3+4i }
    method shape($k) { $k }
}
my $d = Dog.new;

my $c = 0;
$c += $d.bark().chars for ^50;
is $c, 250, 'Str.chars on a method result, accumulated on a warm site';
my $x;
$x = $d.bark().uc for ^20;       is $x, 'WOOF!', 'Str.uc';
$x = $d.legs().abs for ^20;      is $x, 4, 'Int.abs';
$x = $d.weight().floor for ^20;  is $x, 2, 'Num.floor';
$x = $d.ratio().numerator for ^20; is $x, 3, 'Rat.numerator';
$x = $d.good().Int for ^20;      is $x, 1, 'Bool.Int';
$x = $d.z().re for ^20;          is $x, 3, 'Complex.re';
$x = ("ab" ~ "cd").chars for ^20; is $x, 4, 'a concatenation result';

# The same site sees results of another shape.
my @lens;
for ^5 { @lens = ("ab", 12, "xyz", 3.5e0).map(-> $v { $d.shape($v).chars }) }
is-deeply @lens, [2, 2, 3, 3], 'one site, several receiver shapes';

# An augmented method still dispatches to the user code.
use MONKEY-TYPING;
augment class Str { method shout() { self.uc ~ '!' } }
$x = $d.bark().shout for ^20;
is $x, 'WOOF!!', 'an augmented method';

# A row whose answer is a Failure still answers it.
$x = $d.shape("3x").Int for ^3;
isa-ok $x, Failure, 'a failing row answers a Failure';
nok $x.so, 'and the Failure is handled by .so';

# A wrapped built-in method runs its wrapper.
my $wrapped = 0;
Str.^find_method('lc').wrap(-> $self { $wrapped++; callsame });
$x = $d.shape("ABC").lc for ^5;
is ($x, $wrapped), ('abc', 5), 'a wrapped built-in runs its wrapper';
