use Test;

# `and`, `or`, `andthen` and their kin are looser than the comma, also inside
# parentheses, an array composer and a subscript (#23998).

plan 36;

is-deeply (1, 2 and 3, 4), (3, 4), 'and takes the whole list on both sides';
is-deeply (0 or 2, 3 and 4), 0 || 4, 'and is tighter than or';
is-deeply (1, 0 or 5), (1, 0), 'a list with elements is true';
is-deeply (1, 2 andthen .elems, 4), (2, 4), 'andthen has the list as its topic';
is-deeply (1, 2 and 3, 4 or 5, 6), (3, 4), 'a chain of two levels';
is-deeply (0 or 2, 3), (2, 3), 'the right operand is a list';
is-deeply (1; 2, 3 and 4; 5), (1, 4, 5), 'one statement of a semilist';
is-deeply (1, 2 and 3, 4 if 1), (3, 4), 'with a statement modifier';
is-deeply (1, 2 and 3;), 3, 'a trailing semicolon';
is-deeply (1, 2 and 3), 3, 'the value is no list of one';
is-deeply (1 or 2 ... 5), 1, 'a sequence on the right';
is-deeply (0, 2 xor 0, 3), Nil, 'xor of two true lists';
is-deeply (1, 2 orelse 3, 4), (1, 2), 'orelse';
is-deeply (Any orelse 3, 4), (3, 4), 'orelse of an undefined value';
is-deeply (1, 2 Z 3, 4 or 5), ((1, 3), (2, 4)).Seq, 'Z is tighter';
is-deeply (1, 2 and 3 ==> map { $_ + 1 }).List, (4,), 'a feed after it';
is-deeply ((1, 2 and 3), 4), (3, 4), 'nested parentheses';
is-deeply (1, 2 and 3,), (3,), 'a trailing comma';

is-deeply [1, 2 and 3, 4], [3, 4], 'an array composer';
is-deeply [1, 2 and 3], [3], 'an array composer with one value';
is-deeply [0 or 1, 2], [1, 2], 'an array composer: the list on the right';
is-deeply [1 and (1, 2)], [1, 2], 'an array composer: one list flattens';
is-deeply [1, 2 and 3; 4], [3, 4], 'an array composer with a semicolon';
is-deeply [1, 2 and 3 for ^2], [3, 3], 'an array composer with a modifier';
is-deeply [1, 2 for ^2], [(1, 2), (1, 2)], 'a modifier takes the whole list';
is-deeply [1, 2 if 0], [], 'a modifier that does not run';
is-deeply [1, 2, if 1], [1, 2], 'a modifier after a comma';
is-deeply [1, 2 ... 5; 7], [(1, 2, 3, 4, 5).Seq, 7], 'a sequence in a section';
is-deeply [1, 2 if 1; 3], [(1, 2), 3], 'a modifier in a section';

my @a = (1, 2 and 3, 4);
is-deeply @a, [3, 4], 'as an initializer';

my @b = 7, 8, 9;
is @b[0, 1 and 0], 7, 'a positional subscript';
is-deeply @b[0 or 1, 2], (8, 9), 'a positional subscript: the list on the right';

my %h = a => 1, b => 2;
is %h{'a', 'b' and 'a'}, 1, 'an associative subscript';
is-deeply %h{0 or 'a', 'b'}, (1, 2), 'an associative subscript: the list on the right';

my @seen;
@seen.push($_) for (1, 2 and 3, 4);
is-deeply @seen, [3, 4], 'the list of a loop';

my $x;
is-deeply ($x = 1, 2 and 5), 5, 'after an assignment';
