use Test;

plan 8;

# A phaser used as an expression takes the whole comma list as its operand,
# as `once` does: `10 - INIT 2, 3` is `10 - (INIT 2, 3)`.

my @a = (10 - INIT 2, 3);
is-deeply @a, [8], 'INIT inside an infix takes the rest of the list';

is-deeply (INIT 5, 6), (5, 6), 'a parenthesized INIT list';

my $x = BEGIN 1, 2;
is-deeply $x, $(1, 2), 'BEGIN 1, 2 is one list value';

is (ENTER 1, 2).elems, 2, 'ENTER takes the list';

my @b = INIT 4, 5;
is-deeply @b, [4, 5], 'assigned to an array';

sub f(*@a) { @a.elems }
is f(INIT 1, 2), 2, 'in an argument list';

is-deeply [INIT 3, 4], [3, 4], 'inside an array composer';

is-deeply (INIT 1 ... 3), (1, 2, 3), 'a sequence is part of the operand';
