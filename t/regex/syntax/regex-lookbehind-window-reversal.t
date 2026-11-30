use Test;

# A look-behind is matched by reversing the window before the position and
# running the flipped pattern forward over it (#16031). A short window of
# one-codepoint clusters is reversed on the stack, and anything else takes
# the cluster-aware reversal (#19199); both must answer the same.

plan 13;

# ASCII windows (the stack path).
ok "price=42" ~~ / <?after 'price='> \d+ /, 'positive look-behind on a literal';
nok "cost=42" ~~ / <?after 'price='> \d+ /, 'positive look-behind that fails';
nok "12kg 34lb" ~~ / <!after \d> 'lb' /, 'negative look-behind that fails';
is ~("12kg 34 lb" ~~ / <!after \d> 'lb' /), 'lb', 'negative look-behind that holds';
is ~("x\ny" ~~ / <?after \n> y /), 'y', 'a lone newline is one cluster';
is ("abcabc" ~~ / <?after ['ab'|'abc']> 'abc' /).from, 3, 'alternation in a look-behind';
is ~("foo bar" ~~ / <?after ^^ 'foo' \s> 'bar' /), 'bar', 'mirrored anchor in a look-behind';
is (("price=1 price=22" ~~ m:g/ <?after 'price='> \d+ /).map(~*).join(',')), '1,22',
    'look-behind evaluated at every scan position';

# Windows the stack path declines: marks, CRLF, longer than its buffer.
is ~("ae\x[301]b" ~~ / <?after "e\x[301]"> b /), 'b', 'a base with its mark reverses as one cluster';
ok "x\r\ny" ~~ / <?after \x[0d]\x[0a]> y /, 'CRLF reverses as one cluster';
my $long = 'a' x 70;
is ~($long ~ 'Z' ~~ / <?after 'a' ** 70> Z /), 'Z', 'a window longer than the stack buffer';
nok $long ~ 'Z' ~~ / <?after 'a' ** 71> Z /, 'a long window that is one short';

# The bound memoized for a rule-free pattern is the pattern's own, whatever
# the subject: the same literal answers per subject.
is ("ab", "xb", "ab").map({ so $_ ~~ / <?after 'a'> 'b' / }).join(','), 'True,False,True',
    'one look-behind pattern reused across subjects';
