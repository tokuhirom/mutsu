use v6;
use Test;

# A Set, Bag or Mix inside a list is one element to a set operator (#24342).

plan 14;

my \s = set(0, 1);
ok (s,) (<) (set(0, 1), set(1, 2)).Set, 'a list of a Set is a proper subset of a Set of Sets';
ok (s,) (<=) (set(0, 1), set(1, 2)), '`(<=)` of two lists of Sets';
nok (s,) (<=) (0, 1), 'the elements of the Set are not the list\'s';
ok s (elem) (set(0, 1), set(1, 2)), '`(elem)`';
is ((s,) (-) set(7)).elems, 1, '`(-)`';
is ((s,) (|) ()).elems, 1, '`(|)`';
is ((s, s) (|) ()).elems, 1, '... equal Sets are one element';
is ((bag(1, 1, 2),) (|) ()).elems, 1, 'a Bag is one element';
is ((mix(1, 1, 2),) (|) ()).elems, 1, 'a Mix is one element';
is ((s, 5) (&) (5, 6)).elems, 1, '`(&)`';
is ((s, 5) (^) (5, 6)).elems, 2, '`(^)`';
is (s (|) (2, 3)).elems, 4, 'a Set as the whole operand gives its elements';
is ([(|)] s, set(1, 2), set(3)).elems, 4, '... also in a reduction';
is ((1, (2, 3)) (|) ()).elems, 3, 'a list in the list still gives its elements';
