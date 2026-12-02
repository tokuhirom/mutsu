use Test;

# After an operand the expression levels stop at once where no infix can
# start: a closer (`;`, `)`, `]`, `}`), a `{`, or, for the levels tighter
# than item assignment, a `,` (ADR-19807 stage 1). A user infix that starts
# with one of those bytes must still be found there.

plan 6;

sub infix:<,,>($a, $b) { "$a|$b" }
is (1 ,, 2), '1|2', 'a user infix led by a comma';
is (1 + 1 ,, 3 * 2), '2|6', 'its operands parse at the default additive level';

my @list = 1, 2, 3;
is @list.elems, 3, 'a plain comma is still the comma operator';

sub pair-up($x, $y) { "$x/$y" }
is pair-up(1 + 2, 3 * 4), '3/12', 'arguments stop at the comma between them';

my $hit = 0;
if 1 + 1 == 2 { $hit = 1 }
is $hit, 1, 'a condition stops before its block';

is (my $z = 5 * 2), 10, 'an operand stops at a closing parenthesis';
