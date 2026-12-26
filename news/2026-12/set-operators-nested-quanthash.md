# A Set in a list is one element to the set operators

`(set(0, 1),) (<) (set(0, 1), set(1, 2)).Set` was false, because a Set, Bag or
Mix inside a list operand was replaced by its elements. It is one element of
the resulting Set, as in rakudo (#24342).
