# `map`, `grep`, `first` and `unique` called as subs cost less

`map({ ... }, @a)`, `grep({ ... }, @a)`, `first({ ... }, @a)`, `unique(@a)` and
the other list routines written as subs searched for a routine of that name in
the program on every call. A call site that has reached the built-in once now
goes to it directly, until a routine of the name is declared, bound or wrapped.

`unique`, `squish` and `repeated` of an array of plain values, as a sub or as a
method whose answer is kept in a scalar, are made from the array directly.
