use Test;

# A regex modifier holds from where it is written to the end of its group, over
# the `|`, `||`, `&` and `&&` that follow.

plan 36;

is 'BAZ' ~~ / foo | :i x | baz /, 'BAZ', ':i of one branch holds for the next';
is 'BAZ' ~~ / foo || :i x || baz /, 'BAZ', 'the same over ||';
is 'BAZ' ~~ / foo :i | baz /, 'BAZ', ':i at the end of a branch';
is 'BAZ' ~~ / foo | :i | baz /, 'BAZ', ':i as a branch of its own';
is 'BAZ' ~~ / | :i | baz /, 'BAZ', 'the same behind a leading |';
is 'BAZ' ~~ / x | :i x || baz /, 'BAZ', 'from a | branch to a || one';
is 'BAZ' ~~ / x & :i x | baz /, 'BAZ', 'from a & operand to a | branch';
is 'BAZ' ~~ / ... :i & baz /, 'BAZ', 'from one & operand to the next';
is 'BAZ' ~~ / ... :i && baz /, 'BAZ', 'the same over &&';
nok 'FOO' ~~ / foo | :i x | baz /, 'a branch before it is not under it';
nok 'BAZ' ~~ / :i foo | :!i x | baz /, ':!i holds for the next branch, too';
nok 'BAZ' ~~ m:i/ x | :!i x | baz /, ':!i under m:i';
is 'BAZ' ~~ / x | :i(1) x | baz /, 'BAZ', ':i(1)';

is ~('BAZ' ~~ / ( foo | :i x | baz ) /)[0], 'BAZ', 'in a capturing group';
is ~('BAZ' ~~ / ( :i | baz ) /)[0], 'BAZ', 'first in a capturing group';
is ~('BAZ' ~~ / ( :i foo | baz ) /)[0], 'BAZ', 'on the first branch of a capturing group';
is 'BAZ BAZ' ~~ / [ x | :i x | baz ]+ % ' ' /, 'BAZ BAZ', 'in a plain group';
nok 'BAZ' ~~ / ( foo | :i x ) | baz /, 'not out of the group';
nok 'xBAZ' ~~ / [ foo | :i x ] baz /, 'not out of a plain group';
is 'BAZ' ~~ / <?before x | :i x | baz> . /, 'B', 'in a lookahead';

is 'a b' ~~ / x | :s x | a b /, 'a b', ':s';
nok 'ab' ~~ / x | :s x | a b /, 'under :s the blank counts';
is 'á' ~~ / x | :m x | a /, 'á', ':m';
nok 'á' ~~ / a | :m x /, 'a branch before :m compares marks';
is 'xá' ~~ / :m x [ b | :!m b | á ] /, 'xá', ':!m in a group under :m';
nok 'xá' ~~ / :m x [ b | :!m b | a ] /, 'its branches compare marks';
nok 'aaab' ~~ / x | :r x | a+ ab /, ':r';
is 'aaab' ~~ / x | a+ ab | :r x /, 'aaab', 'a branch before :r backtracks';

my token t { x | :i x | baz }
is ~('BAZ' ~~ / <t> /)<t>, 'BAZ', 'in a token';
my token u { x | :!r x | a+ ab }
is ~('aaab' ~~ / <u> /)<u>, 'aaab', ':!r in a token';

nok 'BAZ' ~~ / ':i' | baz /, 'a quoted :i is none';
nok 'BAZ' ~~ / x | <[:i]> | baz /, 'nor one in a character class';
nok 'BAZ' ~~ / x { my $x = :i } | baz /, 'nor one in code';

is 'BAZ' ~~ / :i: baz /, 'BAZ', 'a modifier may take the : of backtrack control';
is 'BAZ' ~~ / :i : baz /, 'BAZ', 'also behind a blank';
is 'BAZ' ~~ / :i: | foo /, '', 'and is still a branch of its own';
