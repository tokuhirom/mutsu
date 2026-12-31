# Arithmetic on a native variable wraps inside a sub too

A sub, named or not, now knows that a variable declared before it is a native
integer: with `my int $v`, `$v + 1` in the sub wraps at 64 bits and `$v ** -1`
is 0, as beside the declaration and as in Rakudo. So do `infix:<+>($v, 1)`,
`-$v` for the smallest `int`, and a power of two `uint`s (#25837).

A loop variable, a parameter in a nested signature or an `our` variable with the
name of a native variable around it no longer wraps.
