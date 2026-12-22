# Uninitialized-value warnings name the variable for `.Str`, `.Numeric` and prefix `+`

`$t.Str` on a type object now warns `Use of uninitialized value $t of type ...`,
as Rakudo does, and so do `.Stringy`, `.Numeric`, `.Int`, `+$t`, `-$t` and
`%h<k> + 1`. The name is the container's: a `:=` alias, an `is rw` parameter or
a `given` topic reports the variable it aliases, an existing element reports its
bare array or hash, and a readonly parameter or `my $b := Int` reports none.

A routine whose parameter held a built-in type object lost the warning of
`$x.Str` when another routine called it, and returned `""` from there instead of
running on. It now warns and continues (#20654).
