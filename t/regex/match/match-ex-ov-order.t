use Test;

# `:ex` answers every way of matching in the order of backtracking and `:ov`
# the first way at each position (#23499).

plan 24;

sub spans($matches) { $matches.map({ (.from, .to) }).List }

is-deeply spans("abaa" ~~ m:ex/[ [ [ . ] ** 2..* || 'a' ] ]*/),
    ((0, 4), (0, 4), (0, 3), (0, 4), (0, 4), (0, 3), (0, 2), (0, 4), (0, 4), (0, 3), (0, 1),
     (0, 0), (1, 4), (1, 4), (1, 3), (1, 1), (2, 4), (2, 4), (2, 3), (2, 2), (3, 4), (3, 3), (4, 4)),
    ':ex keeps the order of backtracking';
is-deeply spans("acb" ~~ m:ov/[ 'b' || [ 'a' || [ 'c' ]?? ] ]/),
    ((0, 1), (1, 1), (2, 3), (3, 3)),
    ':ov takes the first way at each position';

is ("abc" ~~ m:ex/.+?/).map(~*), <a ab abc b bc c>, ':ex of a frugal quantifier';
is ("abc" ~~ m:ov/.+?/).map(~*), <a b c>, ':ov of a frugal quantifier';
is ("abc" ~~ m:ex/.+/).map(~*), <abc ab a bc b c>, ':ex of a greedy quantifier';
is ("abc" ~~ m:ex/a||ab||abc/).map(~*), <a ab abc>, ':ex of a sequential alternation';
is ("abc" ~~ m:ov/a||ab||abc/).map(~*), <a>, ':ov of a sequential alternation';
is ("abc" ~~ m:ex/a|ab|abc/).map(~*), <abc ab a>, ':ex of a longest-token alternation';
is ("abc" ~~ m:ex:ov/.+?/).map(~*), <a ab abc b bc c>, ':ex wins over :ov';
is ("abc" ~~ m:c(1):ex/.+?/).map(~*), <b bc c>, ':ex from a position';

is "abc".match(/.+?/, :ex).map(~*), <a ab abc b bc c>, '.match with :ex';
is "abc".match(/.+?/, :ov).map(~*), <a b c>, '.match with :ov';

is ("abc" ~~ m:x(2):ov/./).map(~*), <a b>, ':x takes that many of :ov';
is ("abc" ~~ m:x(2..3):ov/./).map(~*), <a b c>, ':x with a range';
is ("abc" ~~ m:x(5):ov/./).elems, 0, 'and none when there are fewer';
is ("abc" ~~ m:x(0):ov/./).elems, 0, ':x(0) takes none';
is ("abcd" ~~ m:x(2):ov:g/../).map(~*), <ab bc>, ':x with :ov and :g';
is ("abc" ~~ m:x(4):ex/.+/).map(~*), <abc ab a bc>, ':x counts :ex over all positions';
is ("abc" ~~ m:x(1..*):ex/.+/).map(~*), <abc ab a bc b c>, ':x with an endless range';
is "abc".match(/.+/, :ex, :x(4)).map(~*), <abc ab a bc>, '.match with :ex and :x';

is ("abcd" ~~ m:ov:nth(1, 3)/../).map(~*), <ab cd>, ':nth picks among :ov';
is ~("abc" ~~ m:ov:nth(2)/./), 'b', 'one :nth of :ov is a Match';
is ~("abcd" ~~ m:ex:nth(2)/.+/), 'abc', ':nth picks among :ex';
is ("abcd" ~~ m:ov:nth(2..3):x(2)/../).map(~*), <bc cd>, ':nth and :x with :ov';
