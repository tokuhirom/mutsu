use Test;

# `|` right after a symbolic prefix is a slip, in front of any term.

plan 17;

my @a = 1, 2;

is-deeply (?|1), True, '?|1';
is-deeply (+|"5"), 1, '+|"5" counts the slip';
is-deeply (~|1), '1', '~|1';
is-deeply (-|1), -1, '-|1';
is-deeply (+|:16<ff>), 1, '+|:16<ff>';
is-deeply (+|@a), 2, '+|@a';
is-deeply (?|@a), True, '?|@a';
is-deeply (~|@a), '1 2', '~|@a';

# Between two terms the same characters stay infix operators.
my $x = 6;
class C { method n { 4 } }
constant Q = 4;
is-deeply $x +|1, 7, '$x +|1';
is-deeply $x+|1, 7, '$x+|1';
is-deeply $x +| 1, 7, '$x +| 1';
is-deeply (5 ?|0), True, '5 ?|0';
is-deeply ("a" ~|"b"), 'c', '"a" ~|"b"';
is-deeply C.n +|1, 5, 'a method call and +|1';
is-deeply Q +|2, 6, 'a constant and +|2';
is-deeply @a.elems +|1, 3, '@a.elems +|1';
is-deeply (3 +&1 +|4), 5, 'after another bitwise operator';
