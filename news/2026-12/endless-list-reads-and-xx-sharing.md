# Endless lists are read only as far as needed, and `xx` repeats its container

`$lazy[^0]`, `$lazy[()]` and `$lazy[0^..3]` read no further than the largest
index they name; before, they ran the whole source or died. `@a[*] = 9 xx *`
fills the elements that exist.

`@x xx 2` holds `@x` itself twice, as in Rakudo, so a later `@x.push` shows in
both; `[1, 2] xx 2` still builds a new array each time. An empty Slip repeated
is empty.

A range subscript with a fraction steps from its start: `@a[1.5..3]` is indices
1 and 2.

Operations that need the end of a lazy list (`sort`, `rotate`, `append`, feeds
into an array, the set operators and QuantHash coercions) die with Rakudo's
message, such as "Cannot push a lazy list onto a Array".
