use Test;

# The routines of the Z and X metaoperators take a list of operands (#25012).

plan 14;

is &infix:<X+>(3).raku, '(3,).Seq', 'one operand is a list of one element';
is &infix:<Z+>(3).raku, '(3,).Seq', 'for Z too';
is &infix:<X+>().raku, '().Seq', 'none is an empty list';
is &infix:<Z+>().raku, '().Seq', 'for Z too';
is-deeply &infix:<X+>((1, 2)).List, (3,), 'a lone list holds the operands';
is-deeply &infix:<Z~>((1, 2)).List, ('12',), 'for Z too';
is-deeply &infix:<X+>(((1, 2), (3, 4))).List, (4, 5, 5, 6), 'a list of lists';
is-deeply &infix:<Z+>(((1, 2), (3, 4))).List, (4, 6), 'for Z too';
is-deeply &infix:<X+>($[1, 2]).List, (1, 2), 'an itemized array is one operand';
is-deeply &infix:<X+>([1, 2], [3]).List, (4, 5), 'two operands';
is-deeply &infix:<RX+>(3).List, (3,), 'a reversed one';
is-deeply &infix:<RZ->((1, 2)).List, (-1,), 'a reversed one over a list';
is-deeply ((1, 2), (3, 4)).map(&infix:<Z+>).map(*.List).List, ((3,), (7,)), 'in a map';
sub infix:<xy>($a, $b) { "$a-$b" }
is-deeply &infix:<Zxy>((1, 2)).List, ('1-2',), 'a declared operator';
