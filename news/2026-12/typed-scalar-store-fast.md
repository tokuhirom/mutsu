# Assigning to a typed scalar is cheaper

A store into a scalar declared with a builtin value type, such as `$i = $i + 1`
for `my Int $i`, used to run the general assignment path on every store. When
the value is exactly the declared type (an `Int` into `my Int`, a `Str` into
`my Str`, and the same for `Num` and `Bool`), the store now takes the plain
scalar lane. It costs about 1,400 instructions instead of 4,200. Any other
value is still checked, coerced or reset as before. Text::CSV's `getline`
costs about 3% fewer instructions per row.
