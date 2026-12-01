# `.join` over plain strings, and `my @a = <list>`, stop copying

`bench-string`'s split/join loop (`my @parts = $s.split(" "); @parts.join("-")`)
ran ~39.7k instructions per iteration against Raku++ v5.9.0's ~32.0k (#19748).
Two costs that had nothing to do with splitting made up most of the gap.

`List.join` walked its receiver three times before joining: once for a
zero-denominator Rational, once for a `Proxy`, and once per element with a
recursive probe for anything that needs a user `.Str`. It then copied every
element into a `String` of its own, and the join copied them again. A plain
`Str` element can be none of those things, so a list of plain strings is now
joined in place with `str_prim::join_str_values`, the primitive `nqp::join`
already used (ADR-0117). The general path is unchanged for every other list.
One join of nine words went from ~11.2k to ~2.2k instructions.

A list assignment to an `@` variable kept a clone of the assigned container
alive until the end of the store, so the copy-on-write test that decides
whether the variable needs its own copy always answered "shared" and copied
the list element by element. The value is now moved into the variable's slot.
A list that another holder can still reach (`my @b = @a`) is still copied.

The loop now runs ~29.2k instructions per iteration, below Raku++'s.
