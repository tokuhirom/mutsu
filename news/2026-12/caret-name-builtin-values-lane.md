# `.^name` of a built-in value is answered in the VM

The VM's caret-name lane answered `$obj.^name` and `Type.^name` only for user
classes. On a plain built-in value (`42.^name`, `"a".^name`, `(1, 2).^name`,
`@a.^name`) the call fell through to the general tail of
`try_compiled_method_or_interpret`, the by-name dispatcher. That cost about 7 µs
per call. In the slow-path survey (#20195), `^name` was the method reaching
that tail from the most files: 1,173 of them.

The lane now also takes the plain built-in values (numbers, strings, `Bool`,
lists, arrays, hashes, ranges, quant hashes, pairs, `Seq`, `Slip`, `Version`).
It answers them with the same `dispatch_caret_name` that the general entry's
`^name` arm uses, so a `.^set_name` rename of a built-in type is still seen. A
raw VM collection still names its `BOOT*` type first, as the general entry
asks.

An object, a type object, a mixin, a junction, a code object and a container
keep the general entry, where a user metamethod, a user `^find_method` or a
composition-keyed rename (ADR-0060) is found.

`42.^name.chars + "a".^name.chars + (1, 2).^name.chars` run 200,000 times went
from 1.50 s to 0.15 s in a release build, about 10x faster.
