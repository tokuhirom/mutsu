# Containers of a subset of a coercion type convert what they store

With `subset C of Int()`, `my C @a`, `my C %h` and `has C $.x` checked the value
and kept it as it was (`"4"`). They store `4` now, as `my Int() @a` and `my C $x`
do (#24618). `%h<c>++` on a missing key of a `my Str() %h` stores a `Str` too.
