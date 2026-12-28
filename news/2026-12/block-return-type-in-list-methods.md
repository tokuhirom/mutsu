# `.map`, `.grep`, `.first` and `.sort` honour a block's return type

`@a.map(-> $x --> Str { $x })` ran the block's body in a loop of its own and
never looked at the return type, so a value of another type went through, a
coercion type (`--> Str()`) did not coerce, and a literal (`--> 5`) was
ignored. A block that declares what it returns now goes through the full call,
which checks, coerces or replaces the value, also as the comparator or the key
of `.sort`.

"Type check failed for return value" now shows the value by its `.raku` for
every type, cut when it is long, as Rakudo does: `got Pair (:a(1))` instead of
`got Pair (a 1)`.
