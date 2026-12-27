use Test;

# The terms written after the end of a sequence follow it as they are
# written. Every expected value is what rakudo 2026.11 gives.

plan 14;

is-deeply (1 ... 3, (7, 8)).List, (1, 2, 3, (7, 8)), 'a list stays one term';
is-deeply (1 ... 3, (7, 8), 9).List, (1, 2, 3, (7, 8), 9), 'with a term behind it';
is-deeply (1 ... 3, [5, 6], { a => 1 }).List, (1, 2, 3, [5, 6], { a => 1 }), 'an Array and a Hash';
is-deeply (1 ... (3, (5, 6))).List, (1, 2, 3, (5, 6)), 'inside a list at the end';
is-deeply (1 ... 3, |(5, 6)).List, (1, 2, 3, 5, 6), 'a slip gives its elements';
is-deeply (1 ...^ 3, (7, 8)).List, (1, 2, (7, 8)), 'after an excluded end';
is-deeply (1, 2 ...^ 5, 7, (8, 9)).List, (1, 2, 3, 4, 7, (8, 9)), 'with two seeds';
is-deeply (1 ... * > 3, (7, 8)).List, (1, 2, 3, 4, (7, 8)), 'after a condition';
is-deeply ("a" ... "c", (1, 2)).List, ("a", "b", "c", (1, 2)), 'after strings';
is-deeply (1, * + 2 ... 7, (1, 2)).List, (1, 3, 5, 7, (1, 2)), 'after a generator';
is-deeply (1 ... 3, Nil, 4).List, (1, 2, 3, Any, 4), 'Nil is Any';
my @a = 5, 6;
is-deeply (1 ... 3, @a).List, (1, 2, 3, [5, 6]), 'an array';
is (1 ... 3, (7, 8)).elems, 4, 'the number of terms';
is-deeply (1 ... 3, 10 ... 20).List, (1, 2, 3, 10, 17, 20), 'a second sequence goes on as before';
