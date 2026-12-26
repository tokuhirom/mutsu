# `X`, `Z` and `for` pull an iterator of the program

`(1, 2) X $obj.self`, where the class does `Iterable`, paired the object itself.
`X`, `Z`, their metaoperators and reversed forms (`RZ-`) now read it through
its `iterator`, as rows are asked for, so an iterator without an end works.

- `(1, 2) Z Seq.new($iterator)` was empty, or did not come back.
- `for Obj.new { last if … }` read the whole iterator before its first pass.
- `$o` that holds an object of an `Array` subclass is its `Str` in `1 Z~ $o`.
- `any(Obj.new)` of an object that only does `Iterable` has that object as its
  value.
