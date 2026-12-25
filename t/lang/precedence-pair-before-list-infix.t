use Test;

# `=>` is an item assignment, tighter than the list infixes: `1 => 2 X 3`
# crosses the pair, it does not pair `1` with `2 X 3` (#24119).
# This file passes under both mutsu and raku.

plan 21;

is-deeply (1 => 2 X 3).List, ((1 => 2, 3),), 'X';
is-deeply (1 => 2, 1 => 2 Z 1, 2).List, ((1 => 2, 1), (1 => 2, 2)), 'Z over two lists';
is-deeply ('a' => 1 Z 'b' => 2).List, (('a' => 1, 'b' => 2),), 'pairs on both sides';
is-deeply (1 X 2 => 3).List, ((1, 2 => 3),), 'a pair on the right';
is-deeply ('a' => 1 RX 2).List, ((2, 'a' => 1),), 'RX';
is-deeply ('a' => 1 Z=> 2).List, (('a' => 1) => 2,), 'Z=>';
is-deeply ('a' => 'b' => 1 X 2).List, (('a' => 'b' => 1, 2),), 'a pair in a pair';
dies-ok { eager ('a' => 1, 'b' => 2 X+ 3) }, 'X+ has no number to add to a pair';

my @a = 1 => 2 X 3;
is-deeply @a, [(1 => 2, 3),], 'an array assignment';
my @b = 1 => 2, 1 => 2 Z 1, 2;
is-deeply @b, [(1 => 2, 1), (1 => 2, 2)], 'an array assignment of two pairs';

# A pair in a list infix is no named argument.
sub args(*@pos, *%named) { @pos.elems, %named.elems }
is-deeply args(a => 1 X 2), (2, 0), 'an argument in parentheses';
is-deeply (args a => 1 X 2), (2, 0), 'an argument without parentheses';
is-deeply args(a => 1, b => 2), (0, 2), 'pairs of their own stay named';

my @seen;
@seen.push($_) for 'a' => 1 X 2, 3;
is-deeply @seen, [('a' => 1, 2), ('a' => 1, 3)], 'a statement modifier';

# What is tighter than `=>` still belongs to the value.
is-deeply (a => 1 + 2), (a => 3), 'an addition';
is-deeply (a => 0 || 3), (a => 3), 'an or';
is-deeply (a => 1 ?? 2 !! 3), (a => 2), 'a conditional';
is-deeply (a => my $x = 5), (a => 5), 'an assignment';

# Sequences.
is-deeply (1 => 2, 1 => 2 ... *)[^3], (1 => 2, 1 => 2, 1 => 2), 'two equal pairs repeat';
throws-like { eager (1 => 2 ... 5) }, X::Method::NotFound, method => 'succ', 'a pair has no successor';
is-deeply (Any, Any ... *)[^3], (Any, Any, Any), 'two equal type objects repeat';
