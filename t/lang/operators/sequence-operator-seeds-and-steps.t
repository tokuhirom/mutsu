use Test;

# Seeds of `...`: the first one that is the endpoint ends the sequence, equal
# seeds step by zero, and strings step by .succ/.pred.

plan 34;

is-deeply (1, 1 ... 1).List, (1,), 'two equal seeds at the endpoint';
is-deeply (1, 1, 1 ...^ 1).List, (), 'excluded endpoint';
is-deeply (1, 2, 2 ... 2).List, (1, 2), 'seeds that form no progression';
is-deeply (1, 2, 3, 4 ... 2).List, (1, 2), 'endpoint among the seeds';
is-deeply (1, 1, * + * ... 1).List, (1,), 'generator with a seed at the endpoint';
is-deeply (2, 2 ... 2, 3, 4).List, (2, 3, 4), 'terms after the endpoint';
is-deeply (1+0i, 1+0i ... 1+0i).List, (1+0i,), 'Complex seeds';
is-deeply (1, 1 ... 5).List, (), 'equal seeds below the endpoint';
is-deeply (1, 1 ... 0)[^4], (1, 1, 1, 1), 'equal seeds above the endpoint';
my $c = 5;
is-deeply ($c, $c ... *)[^4], (5, 5, 5, 5), 'the same variable twice';

is-deeply ("a", "a" ... "a").List, ("a",), 'equal strings at the endpoint';
is-deeply ("a", "a" ... "c").List, <a a b c>.List, 'equal strings below the endpoint';
is-deeply ("c", "c" ... "a").List, <c c b a>.List, 'equal strings above the endpoint';
is-deeply ("a", "b" ... "a").List, ("a",), 'string endpoint among the seeds';
is-deeply ("c", "b", "a" ... "e").List, <c b a b c d e>.List, 'turning towards the endpoint';
is-deeply ("x", "y" ... "ab").List, ("x", |("y" ... "a")), 'descending below the endpoint once';
is-deeply ("f", "e" ... "cc").List, <f e d c>.List, 'descending past a longer endpoint';
is-deeply ("Y", "Z" ... "c").List, <Y Z>.List, 'ends where the strings outgrow the endpoint';
is-deeply ("ab", "ac" ... "b").List, <ab ac>.List, 'seeds longer than the endpoint';
is-deeply ("a" ... "e").List, <a b c d e>.List, 'one seed';

is-deeply ("x" ... *)[^5], <x y z aa ab>.List, 'endless strings step by .succ';
is-deeply ("A", "B" ... *)[25 .. 28], <Z AA AB AC>.List, 'two seeds too';
is ("a" ... *)[39], 'an', 'an element far into the sequence';
is-deeply ("c", "b" ... *)[^3], <c b a>.List, 'endless downwards';
throws-like { ("c", "b" ... *)[3] }, Exception, 'nothing before "a"', message => /'Decrement out of range'/;
is-deeply ("c", "b" ... { $_ eq "zz" })[^3], <c b a>.List, 'terms before the failing one';
ok ("x" ... *).is-lazy, 'an endless string sequence is lazy';

is-deeply (0.5, 1 ... *)[39], 20.0, 'a fractional step far into the sequence';
is-deeply (1/3, 2/3 ... *)[50], 17.0, 'thirds stay exact';
is-deeply (1+0i, 2+0i ... *)[40], 41+0i, 'Complex';
is (Date.new("2020-01-01") ... *)[40], '2020-02-10', 'dates';
is-deeply (9223372036854775806, 9223372036854775807 ... *)[^4],
    (9223372036854775806, 9223372036854775807, 9223372036854775808, 9223372036854775809),
    'past 64 bits';
is-deeply (2**70, 2**70 + 1 ... 2**70 + 3).List, (2**70, 2**70 + 1, 2**70 + 2, 2**70 + 3), 'big seeds and endpoint';
is-deeply (1, 3 ... *)[100], 201, 'whole steps';
