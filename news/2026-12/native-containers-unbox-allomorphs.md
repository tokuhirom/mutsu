# A native variable, element or parameter holds the number in `<3>`

`my int @a; @a[0] = <3>`, `($n, $k) = <3>, 4` for a `my int $n`, and `f(<3>)`
for an `int $x` kept the `IntStr`. They hold `3` now; a `str` holds `"3"`.
