# NaN sorts after every number

`.max`, `.min`, `.minmax` and `.sort` ordered `NaN` as equal to an `Int`, a
`Rat` or a big integer, so `(1, NaN).max` was `1` and `(3, NaN, 1, 2).sort` was
left unsorted. They follow `cmp` now, which puts `NaN` last.
