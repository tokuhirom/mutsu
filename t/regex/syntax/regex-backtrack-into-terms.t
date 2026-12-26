use Test;

# Which terms give characters back, and which alternative is entered first.
plan 19;

nok "aab" ~~ / <ident> b /, '<ident> gives no character back';
nok "aab" ~~ / <.ident> b /, 'nor does <.ident>';
nok "aab" ~~ / <ident> ** 2 /, 'so one word is not two identifiers';
is ("aab" ~~ m:ex/ <ident> /).map(~*).join(' '), 'aab ab b', ':ex sees one end per start';
grammar Own { regex TOP { <ident> b }; regex ident { \w+ } }
is ~Own.parse("aab"), 'aab', 'a regex of that name in the grammar still backtracks';

# A written `?` is stronger than the ratchet around it, as `!` is.
is ~("ab"  ~~ m:r/ ^ [a | ab]+? c | ^ [a | ab]*? b /), 'ab', 'a frugal group is re-entered under :r';
is ~("aab" ~~ m:r/ ^ [\w+]+? b /), 'aab', 'and so is its only term';
is ~("aab" ~~ m:r/ ^ [\w+]?? b /), 'aab', 'the same for ??';
is ~("abc" ~~ m:r/ ^ [a || ab]+? c /), 'abc', 'the same for ||';
nok "aab" ~~ m:r/ ^ (\w+)+? b /, 'the inside of a capture group still commits';
nok "aab" ~~ m:r/ ^ [\w+ <?>]+? b /, 'and so do the terms of a longer group';
nok "aab" ~~ m:r/ ^ [\w+]+ b /, 'an unmarked quantifier commits';
my token t { [a | ab]+? b }
is ~("ab" ~~ / <t> /), 'ab', 'a frugal group in a token';

# A bounded count belongs to the declarative prefix up to its maximum.
is ~("aab"   ~~ / a | a ** 0..5 b /), 'aab', '** 0..5';
is ~("aaab"  ~~ / aa | a ** 1..3 b /), 'aaab', '** 1..3';
is ~("aab"   ~~ / a | \w ** ^3 /), 'aa', '** ^3';
is ~("a,a,a" ~~ / 'a,a' | a ** 1..5 % ',' /), 'a,a,a', '** 1..5 with a separator';
is ~("aaa"   ~~ / aaa | a ** 1..3 /), 'aaa', 'a tie is no problem';
is ~("aab"   ~~ / a | a ** 0 aab /), 'a', '** 0 ends the prefix';
