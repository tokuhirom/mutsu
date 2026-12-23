# `sprintf` no longer prints 0 for a value without a number

A numeric directive now asks its argument for a number the way Rakudo does:
`%d` and the other integer directives for `.Int`, `%f`, `%e` and `%g` for
`.Numeric`, and a type object for `.Numeric` under either. A value that has none
(`sprintf("%d", (a => 1))`, `NaN` under `%d`) dies with "Directive %d not
applicable for value of type Pair" instead of printing `0`, and big integers,
`Bool`, enum values, `Set`s and `Complex` numbers without an imaginary part
print their value under every numeric directive. `.fmt` follows the same rules
(#23399).
