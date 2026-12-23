# `.map(...).List` is a List to every type check

`@a.map(...).List`, which runs its block only as the elements are read
([#23156](https://github.com/tokuhirom/mutsu/issues/23156)), answered some type
checks as the `Seq` behind it: `~~ Sequence` was true, `.isa(List)` was false,
and a `Sequence` parameter accepted it. It now answers as any other List. The
same fix makes `(1, 2, 3).isa(Array)` false. Counting such a List (`.elems`,
`.end`) and checking its type no longer take the slow general path.
