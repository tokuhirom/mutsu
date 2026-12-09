# A BEGIN reaches `%GLOBAL::h` and `@GLOBAL::a` at parse time

A parse-time `BEGIN` now reaches the unit's `our %h` / `our @a` by its stash
name as well (ADR-20414 B1, #20606): `our %k; BEGIN { %GLOBAL::k<c> = 3 }` no
longer stays in the BEGIN-time prologue, where it held every later `BEGIN` and
computed constant back. For the run, `%GLOBAL::k` is bound to the same shared
cell as the pad's `%k`, and an element store into a package-qualified container
bound to a cell now writes through the cell instead of vivifying a fresh hash
in its place. The loader also names a variable spelled both ways once.
