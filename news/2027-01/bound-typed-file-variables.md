# Assigning to a module's variable that is bound to a typed container checks the type

With `my @v := Array[Int].new(5)` at file level of a module, `@v = "q", 1` in
one of its subs stored the strings into the `Array[Int]`; only a store of one
element was checked. Both are refused now, as in rakudo. The same holds for
hashes and for `our` variables of a `unit module`.
