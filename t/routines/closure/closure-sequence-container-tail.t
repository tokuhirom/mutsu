use Test;

# The value of a sequence's closure is the element, also when the closure ends
# in a variable: `4` ends the sequence.

plan 6;

is-deeply (1, { my $n = $_; $n++; $n } ... 4).List, (1, 2, 3, 4), 'a block';
is-deeply (1, -> $a { my $n = $a; $n++; $n } ... 4).List, (1, 2, 3, 4), 'a pointy block';
is-deeply (1, -> $a { my $n = $a; $n++; $n } ...^ 4).List, (1, 2, 3), 'an excluded endpoint';
is-deeply (1, 1, -> $a, $b { my $n = $a; $n += $b; $n } ... 8).List, (1, 1, 2, 3, 5, 8), 'two parameters';
is-deeply (1, { my $n = $_ + 1; $n } ... * > 3).List, (1, 2, 3, 4), 'a closure endpoint';

my $kept = 1;
my @s = (1, { $kept++; $kept } ... 4);
is-deeply @s, [1, 2, 3, 4], 'an element does not follow later writes to the variable';
