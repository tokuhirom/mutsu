use Test;

# `**!` lets a ratcheting regex backtrack into the repetitions (#23709).

plan 14;

is "xaaa" ~~ /:r x a**!2..4 a/, 'xaaa', 'a**!2..4';
is "xaaa" ~~ /:r x a**:!2..4 a/, 'xaaa', 'a**:!2..4';
is "xaaa" ~~ /:r x a ** :! 2..4 a/, 'xaaa', 'with blanks';
is "xaaa" ~~ /:r x a**!{2..4} a/, 'xaaa', 'a**!{2..4}';
is "xaaa" ~~ /:r x a**!2..* a/, 'xaaa', 'a**!2..*';
is "xaaa" ~~ /:r x [a]**!2..4 a/, 'xaaa', 'a group';
is "xa,a,a" ~~ /:r x a**!2..4 % ',' ',a'/, 'xa,a,a', 'with a separator';
is "aaa" ~~ token { a**!1..3 a }, 'aaa', 'in a token';
my $s = 'a';
is "xaaa" ~~ /:r x $s**!2..4 a/, 'xaaa', 'an interpolated variable';

nok "xaaa" ~~ /:r x a**2..4 a/, 'a plain ** commits under :ratchet';
nok "xaaa" ~~ /x a**:2..4 a/, 'and **: commits without it';
is "xaaa" ~~ /x a**2..4 a/, 'xaaa', 'a plain ** backtracks without :ratchet';
is "xaaa" ~~ /x a**!2..4 a/, 'xaaa', 'and so does **!';
is "xaaa" ~~ /:r x a**?2..4 a/, 'xaaa', 'a frugal **? is unchanged';
