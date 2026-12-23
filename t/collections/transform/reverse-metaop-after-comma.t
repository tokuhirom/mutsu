use Test;

# `R` keeps the precedence of the operator under it, so a reversed operator is
# tighter than the comma unless that operator is a list infix (#23345).

plan 28;

sub pair-of($l, $r) { "$l: $r" }
sub count(*@a) { @a.elems }

# The comma ends the left operand.
is-deeply [1, 2 R- 5, 3], [1, 3, 3], 'R- in an array composer';
is-deeply (1, 2 R- 5, 3), (1, 3, 3), 'R- in a parenthesized list';
is-deeply (1, 2 R~ 3), (1, '32'), 'R~ in a parenthesized list';
my @a = 1, 2 R- 5, 3;
is-deeply @a, [1, 3, 3], 'R- in a list assignment';
is pair-of('a', 1 R- 2), 'a: 1', 'R- in a call with parentheses';
is (pair-of 'a', 1 R- 2), 'a: 1', 'R- in a listop call';
is count(1, 2 R- 3), 2, 'a slurpy takes both arguments';
is-deeply [1, 2 R** 3], [1, 9], 'R**';
is-deeply (1, 2 R=> 1), (1, 1 => 2), 'R=>';
is-deeply [1, 1 R[-] 2], [1, 1], 'R[-]';
is-deeply [1, 0 R|| 3], [1, 3], 'R||';
is-deeply [1, 2 Rcmp 3], [1, More], 'Rcmp';
is-deeply [1, 2 Rdiv 6], [1, 3], 'Rdiv';
is-deeply [1, 2 R!= 3], [1, True], 'R!=';
is-deeply (1 R- 2,), (1,), 'a list of one reversed operation';
is-deeply (1, 2 R- 3, 4 R- 5), (1, 1, 1), 'two reversed operations';
is-deeply (1, 2 R- 3 Z 4, 5), ((1, 4), (1, 5)).Seq, 'R- in an operand of Z';

# A reversed list infix is looser than the comma on both sides.
is-deeply (1, 2 RZ 3, 4), ((3, 1), (4, 2)).Seq, 'RZ';
is-deeply (1, 2 RZ~ 3, 4), ('31', '42').Seq, 'RZ~';
is-deeply (1, 2 RZ+ 3, 4), (4, 6).Seq, 'RZ+';
is-deeply (1, 2 RX~ 3, 4), ('31', '32', '41', '42').Seq, 'RX~';
is-deeply (1, 2 RX- 3, 4), (2, 1, 3, 2).Seq, 'RX-';
is-deeply (1, 2 Z~ 3, 4), ('13', '24').Seq, 'Z~ is unchanged';
is-deeply (1, 2 X- 3, 4), (-2, -3, -1, -2).Seq, 'X- is unchanged';

# `Z` and `X` over a loose operator still take the comma list on the right.
is-deeply (<a b> X, 1, 2 X, <x y>).elems, 8, 'X, in a chain';
is-deeply (1, 2 Z, 3, 4), ((1, 3), (2, 4)).Seq, 'Z,';
is-deeply (1, 0 Zand 3, 4), (3, 0).Seq, 'Zand';
is-deeply (1, 2 [RZ] 3, 4), ((3, 1), (4, 2)).Seq, '[RZ]';
