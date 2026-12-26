use Test;

# The default and the `where` of a parameter read a `my \v` or `my &v` of the
# scope the routine is written in, not one of the block that calls it. rakudo
# does the same.

plan 12;

my \v = 1;
my &w = { 1 };

sub default-of($x = v) { $x }
sub sum-of($x = v + 1) { $x }
sub named-of(:$x = v) { $x }
sub nested-of([$, $x = v]) { $x }
sub block-of($x = { v }) { $x() }
sub code-of($x = w()) { $x }
sub where-of($x where * == v) { $x }
sub where-block-of($x where { $x == v }) { $x }
multi multi-of($x = v) { $x }
sub inner-of { my sub g($x = v) { $x }; &g }
sub own-of(\v, $x = v) { $x }
sub made(\v) { sub ($x = v) { $x } }

{
    my \v = 2;
    my &w = { 2 };
    is default-of(), 1, 'a default';
    is sum-of(), 2, 'an expression';
    is named-of(), 1, 'of a named parameter';
    is nested-of([0]), 1, 'of a sub-signature';
    is block-of(), 1, 'in a block';
    is code-of(), 1, 'a code variable';
    is where-of(1), 1, 'a where';
    is where-block-of(1), 1, 'a where block';
    is multi-of(), 1, 'of a multi';
    is inner-of()(), 1, 'of a sub in a sub';
    is own-of(9), 9, 'a parameter is nearer';
    is made(4)(), 4, 'of a closure';
}
