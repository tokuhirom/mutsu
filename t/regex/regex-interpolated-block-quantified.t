use v6;
use Test;

# `<{ ... }>` is an atom like any other: it takes a quantifier and gives back
# what the rest of the regex needs (#23923).

plan 14;

is ~('aab' ~~ / <{ '\w+' }> b /), 'aab', 'the interpolated regex backtracks';
my $n = 0;
'aab' ~~ / <{ $n++; '\w+' }> b /;
is $n, 1, '... without running the block again';
is ~('aab' ~~ / (.) <{ ~$0 }> b /), 'aab', 'it sees the captures so far';
is ~('aab' ~~ / <{ '(a)' }>+ (b) /), 'aab', 'quantified';
is ~('a,a' ~~ / <{ 'a' }>+ % ',' /), 'a,a', '... with a separator';
is ~('aaa' ~~ / <{ 'a' }> ** 2..* /), 'aaa', '... with a range';
is ~('aaa' ~~ / <{ 'a' }>+? /), 'a', '... frugal';
nok 'aaab' ~~ / ^ <{ '\w' }>*: b /, '... ratcheting';
is ~('AAb' ~~ / :i <{ 'a' }>+ B /), 'AAb', '`:i` reaches into it';
is ~('AAb' ~~ / :i <{ 'a+' }> B /), 'AAb', '... quantified inside';
is ~('aab' ~~ / <?before <{ '\w+' }> b> . /), 'a', 'in a lookahead';
is 'xaab'.subst(/ <{ 'a' }>+ /, '-', :g), 'x-b', 'in a substitution';
is 'aab'.match(/ <{ '\w+' }> /, :ex)».Str.sort, <a a aa aab ab b>, 'exhaustively';
grammar G { token TOP { <num(7)> }; token num($m) { [ <{ "<[0..$m]>" }>+ ]+ % '_' } }
is ~G.parse('12_7'), '12_7', 'in a token with a parameter';
