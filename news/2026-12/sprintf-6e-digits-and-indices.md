# `sprintf` of 6.e: exact digits, and arguments named by index

Under `use v6.e.PREVIEW`:

- `%e`, `%f` and `%g` write the digits of the exact value, and a tie goes to the even digit: `sprintf("%.0f", 2.5)` is `2`, `sprintf("%.0e", 99999.95e0)` is `1e+05`. `Inf` and `NaN` are padded with spaces under the `0` flag. 6.d keeps rounding halves up.
- A width or precision can name its argument: `sprintf('%2$*1$d', 6, 42)`, `%.*2$f`.
- A format needs the arguments its indices name (`sprintf('%2$s', 1)` is refused, as is index 0) and ignores the ones left over.
- A negative precision from an argument counts as none for the float directives.
- `Format.count` is `Inf` for a format with an index, `.directives` go by argument, and `Format.handle-iterator` exists.
