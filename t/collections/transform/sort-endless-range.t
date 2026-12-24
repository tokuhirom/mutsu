use Test;

# An endless range is sorted already: .sort answers its Seq, still lazy (#23527).

plan 8;

isa-ok (1..*).sort, Seq, '(1..*).sort is a Seq';
ok (1..*).sort.is-lazy, 'which is lazy';
is-deeply (1..Inf).sort.head(3).List, (1, 2, 3), 'and has the elements of the range';
is-deeply (1.5..*).sort.head(2).List, (1.5, 2.5), 'a Rat range';
is-deeply ("a"^..*).sort.head(2).List, ("b", "c"), 'a Str range without its start';
is-deeply sort(1..*).head(2).List, (1, 2), 'the sub form';
throws-like { (1..*).sort(-*) }, X::Cannot::Lazy, message => 'Cannot sort a lazy list',
    'a comparator cannot reorder it';
throws-like { (1..*).List.sort.sink }, X::Cannot::Lazy, 'a lazy list is still refused';
