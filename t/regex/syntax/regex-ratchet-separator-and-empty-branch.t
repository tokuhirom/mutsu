use v6;
use Test;

# What `:r` leaves to backtracking around `%%`, the empty branch that modifiers
# written in front of an operator make, and captures under `&&` (#24939).

plan 41;

# `%%` under `:r`
is "1,2" ~~ /:r 1+ %% ',' ','/, '1,', 'a trailing separator is given back';
is "1,1,2" ~~ /:r ^ 1+ %% ',' ',1,2'/, '1,1,2', 'so is an iteration';
is "1,1" ~~ token { ^ 1+ %% ',' ',1' }, '1,1', 'in a token too';
nok "1,1" ~~ /:r ^ 1+ % ',' ',1'/, '% keeps what it took';
nok "1,1,2" ~~ /:r ^ 1+: %% ',' '1,2'/, 'a written : commits the iterations';
is "1,1,2" ~~ /:r ^ 1+: %% ',' ',2'/, '1,1,2', '... but not a trailing separator';
nok "1,,1" ~~ /:r ^ 1+ %% [','+] ',1'/, 'a separator is matched once';
{
    my token list { 1+ %% ',' }
    nok "1,2" ~~ /<list> ','/, 'a token called as a rule gives nothing back';
}

# adverbs around a separator
is "1a1" ~~ /:i 1+ % A/, '1a1', ':i reaches the separator';
is "1a1" ~~ m:i/1+ %% [A]/, '1a1', 'm:i as well';
is "1a1" ~~ /:i 1+ % [:!i A]/, '1', ':!i in it wins';
is "1á1" ~~ /:m 1+ % a/, '1á1', ':m reaches it';
is "1,,1" ~~ /^ 1+: % [',' || ',,'] $/, '1,,1', 'a : on the atom does not commit the separator';

# an empty first branch
is "ab" ~~ /:r || b/, '', ':r in front of || is a branch';
is "ab" ~~ /:i || b/, '', ':i';
is "ab" ~~ /:s | b/, '', ':s in front of |';
is "ab" ~~ /:my $x; || b/, '', 'a declaration';
nok "ab" ~~ /:r && b/, 'an empty conjunct';
nok "ab" ~~ /[:r & b]/, 'in a group';
is "ab" ~~ token { :i || ab }, '', 'in a token';
is "ab" ~~ m:r/|| b/, 'b', 'an adverb of the match is no branch';
is "ab" ~~ m:i/| B/, 'b', 'nor is :i';
is "ab" ~~ token { || b }, 'b', 'nor the :r of a token';
is "ab" ~~ rule { | ab }, 'ab', 'nor the :r:s of a rule';
is rx:i/| b/.gist, 'rx:i/| b/', 'the regex shows as written';

# :ex and :r
sub all-of($m) { $m.map(~*).join('|') }
is all-of("aab" ~~ m:ex/:r a+/), 'aa', ':ex under :r has one match';
is all-of("aab".match(token { a+ }, :ex)), 'aa', 'and so for a token';
is all-of("aab" ~~ m:ex/a+ :r/), 'aa', 'the mode at the end counts';
is all-of("aab" ~~ m:ex/:r a+ :!r/), 'aa|a', '... :!r too';
is all-of("aab" ~~ m:ex/[:r a+]/), 'aa|a', 'a mode in a group does not';
is all-of("aab" ~~ m:ov/:r a+/), 'aa|a', ':ov does not care';

# captures under a conjunction
"n" ~~ /[<digit>+ && .]? n/;
is-deeply $<digit>.elems, 0, 'a quantified name that did not match is an empty list';
isa-ok $<digit>, Positional, '... a list';
"n" ~~ /[(\d)+ & .] | n/;
isa-ok $0, Positional, 'a quantified group, too';
"55" ~~ /[(\d) && (.)]+/;
is $/.list.elems, 2, 'each group has one slot under a quantifier';
is $1.join('|'), '5|5', '... with a match for each iteration';
"5,6" ~~ /[(\d) && (.)]+ % ','/;
is $0.join('|'), '5|6', 'with a separator';
"n5" ~~ /[(\d) && (.)]? n (\d)/;
is $2, '5', 'the slots of a conjunction that did not match count';

# scanning a class with a space in it
is "abc" ~~ /<?before <[\w] - [b]> || b>./, 'a', '<[…] - […]> in a lookahead';
is "b" ~~ / <[\w] - [b]> || b /, 'b', '... and outside of one';
is "|" ~~ / <[\w] + [|]> | b /, '|', 'with an operator character in it';
