use Test;

# `<->` in the words of a `for` header is a word, not the arrow of a block.
plan 5;

my @seen;
for <a <-> b> { @seen.push: $_ }
is-deeply @seen, ['a', '<->', 'b'], 'in a word list, with a plain block';

@seen = ();
for <a prefix:<-> b> -> $word { @seen.push: $word }
is-deeply @seen, ['a', 'prefix:<->', 'b'], 'in an operator name, with a pointy block';

my @numbers = 1, 2, 3;
for @numbers <-> $n { $n *= 2 }
is-deeply @numbers, [2, 4, 6], 'the arrow of a block still is one';

my @pairs = 1, 2, 3, 4;
for @pairs <-> $a, $b { ($a, $b) = ($b, $a) }
is-deeply @pairs, [2, 1, 4, 3], 'with two parameters';

my ($x, $y) = 5, 6;
for $x, $y <-> $v { $v++ }
is "$x $y", '6 7', 'after a list';
