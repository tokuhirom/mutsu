use v6;
use Test;

# A `*` inside the list that indexes an array stands for all of its elements,
# as one list.

plan 9;

my @a = <a b c>;
is-deeply @a[(*,)], (<a b c>.List,), 'alone in a list';
is-deeply @a[*, 1], (<a b c>.List, 'b'), 'beside an index';
is-deeply @a[(1, *)], ('b', <a b c>.List), 'after an index';
is-deeply @a[(*, *-1)], (<a b c>.List, 'c'), 'beside a WhateverCode';
is-deeply @a[(0, (*, 1))], ('a', (<a b c>.List, 'b')), 'in a nested list';
is-deeply @a[* xx 1], (<a b c>.List,), 'from a repetition';
is-deeply <a b c>[(*,)], (<a b c>.List,), 'on a List';
is-deeply (1..3)[(*,)], ((1, 2, 3),), 'on a Range';
is-deeply (1..3).Seq[(*,)], ((1, 2, 3),), 'on a Seq';
