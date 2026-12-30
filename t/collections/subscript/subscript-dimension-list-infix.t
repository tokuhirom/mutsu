use Test;

plan 11;

# A list infix in a subscript takes everything ahead of it as its left operand,
# as it does between parentheses.
my @a = 0..6;
is-deeply @a[0, 1 X+ 2], (2, 3), 'X+ behind a comma';
is-deeply @a[1 X+ 2, 0], (3, 1), 'X+ ahead of a comma';
is-deeply @a[0, 1 Z+ 2, 3], (2, 4), 'Z+ between two lists';
is-deeply @a[1, 5 minmax 2], (1, 2, 3, 4, 5), 'minmax behind a comma';
is-deeply @a[0, 1 X+ 2,], (2, 3), 'with a trailing comma';
is-deeply @a[0, 9 X+ 2]:exists, (True, False), 'with an adverb';

my %h = a1 => 1, b1 => 2;
is-deeply %h{<a b> X~ 1}, (1, 2), 'a word list ahead of X~';
is-deeply %h{'a', 'b' X~ 1}, (1, 2), 'a list ahead of X~';

my @rows = [1, 2], [3, 4];
is-deeply @rows[0, 1 X+ 0; 1], (2, 4), 'in one dimension of two';

my @w = 0..6;
@w[0, 1 X+ 2] = 'x', 'y';
is-deeply @w.head(4).List, (0, 1, 'x', 'y'), 'a store to such a slice';
is-deeply @a[0, 1], (0, 1), 'a plain list is as before';
