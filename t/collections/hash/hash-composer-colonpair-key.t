use Test;

# In `{ :a => 3 }` the colonpair is the key of the pair, not a pair whose value
# is replaced (#24144). This file passes under both mutsu and raku.

plan 5;

is-deeply {:a => 3}, {"a\tTrue" => 3}, ':a => 3';
is-deeply {:a(1) => 3}, {"a\t1" => 3}, ':a(1) => 3';
is-deeply {:!a => 3}, {"a\tFalse" => 3}, ':!a => 3';
is-deeply {b => 1, :a => 3}, {:b(1), "a\tTrue" => 3}, 'after another pair';
is-deeply {:a, :b(2)}, {a => True, b => 2}, 'colonpairs alone';
