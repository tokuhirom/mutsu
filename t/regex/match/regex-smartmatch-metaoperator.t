use Test;

# `X~~`, `Z~~` and `»~~»` against a regex answer what the plain `~~` does, a
# Match or Nil, and leave the caller's `$/` alone (#24249).

plan 13;

"xx" ~~ /x/;

is-deeply (<a b> X~~ /b/).map(*.^name).List, ('Nil', 'Match'), 'X~~ answers Nil and a Match';
is ~(<a b> X~~ /b/)[1], 'b', 'the Match of X~~';
is ~$/, 'x', 'X~~ keeps $/';

is ~(<a b> Z~~ /a/, /b/)[1], 'b', 'the Match of Z~~';
is ~$/, 'x', 'Z~~ keeps $/';

is ~(<a b> »~~» /b/)[1], 'b', 'the Match of »~~»';
is ~$/, 'x', '»~~» keeps $/';

is ~((1..*).map(~*) X~~ /3/)[2], '3', 'the Match of a lazy X~~';
is ~$/, 'x', 'a lazy X~~ keeps $/';

is-deeply (<1 2> X~~ 1, 2).List, (True, False, False, True), 'other matchers answer Bool';

is ~infix:<~~>("b", /b/), 'b', 'the routine form answers the Match';
is ~$/, 'b', 'and sets $/';
is ~(/c/ R~~ "c"), 'c', 'so does R~~';
