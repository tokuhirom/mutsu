use Test;

# A 0-arg pure built-in method on a scalar receiver, in JIT code whose site
# memo holds the method-table row, calls the row's handler from a scalar-row
# arm (`vm_jit_scalar_row_arm`). Each change below happens after the loop has
# been compiled (well past the JIT threshold), so the arm must notice it and
# take the generic path.

plan 12;

class Dog {
    method bark() { "Woof!" }
    method name() { $*NAME }
    method num()  { 2.5e0 }
}
my $d = Dog.new;

# A hot site on a method's result, then on a variable.
sub barks($n) { my $c = 0; $c += $d.bark().chars for ^$n; $c }
is barks(400), 2000, 'a hot temporary .chars';
is barks(400), 2000, 'and again with the compiled arm';
sub vlen(@s) { my $c = 0; for @s -> $s { $c += $s.chars }; $c }
is vlen(flat <a bb ccc> xx 200), 1200, 'a hot .chars on a variable';

# The receiver's shape changes under the compiled site.
sub lens(@v) { my @r; @r.push: $_.chars for @v; @r }
lens(('abc' xx 400).List) for ^2;
is-deeply lens(('ab', 12345, 3.5e0, 'xyz').List), [2, 5, 3, 3],
    'another receiver shape takes the generic path';

# A non-scalar answer is still HLL-ized as before.
sub words-of($n) { my @r; @r = $d.bark().comb for ^$n; @r }
is-deeply words-of(400), [<W o o f !>], 'a list answer';

# The handler's answer is a Failure.
sub ints(@v) { my @r; @r.push: $_.Int for @v; @r }
ints(('1' xx 400).List) for ^2;
my @r = ints(('7', 'x9').List);
is @r[0], 7, 'a good answer beside a failing one';
isa-ok @r[1], Failure, 'a failing row still answers a Failure';
nok @r[1].so, 'and the Failure is handled';

# A temporary of a dynamic variable's value.
sub names($n) { my $c = 0; $c += $d.name().chars for ^$n; $c }
{ my $*NAME = 'Rex'; is names(400), 1200, 'a dynamic value' }
{ my $*NAME = 'Fluffy'; is names(400), 2400, 'and another one' }

# Other scalar shapes on a hot temporary.
sub floors($n) { my $c = 0; $c += $d.num().floor for ^$n; $c }
is floors(400), 800, 'Num.floor on a hot temporary';
sub uc-of($n) { my $x; $x = $d.bark().uc for ^$n; $x }
is uc-of(400), 'WOOF!', 'Str.uc on a hot temporary';
