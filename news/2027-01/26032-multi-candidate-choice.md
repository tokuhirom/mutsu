# Multi dispatch picks Rakudo's candidate in more cases

- An optional array parameter or a slurpy no longer makes a `multi method` narrower: `multi method f($a)` wins over `multi method f($a, @b = [1])` for `f(5)`.
- A sub-signature does not make up for a slurpy: `multi f(@a)` wins over `multi f([$x, $y], |)`.
- `is rw` parameters refuse a type of the program and an enum value written as a bare word.
- The `where` clause of one parameter does not run when a later argument does not fit its type.
- `Str()` refuses a `Mu` in a dispatch, decodes an encoded string, and dies with `X::Buf::AsStr` for other buffers.
- A `proto` refuses names and counts of arguments that its own signature does not take.
- A call is refused at compile time when no candidate takes its number of arguments. When one does, only a family without a narrower candidate is refused there; otherwise the dispatch refuses the call at run time.
