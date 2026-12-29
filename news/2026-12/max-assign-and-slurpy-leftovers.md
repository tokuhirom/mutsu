# `max=` on an undefined variable, and more slurpy values that refuse a write

- `$x max= $y` starts an undefined `$x` at `-Inf` and `min=` at `Inf`, as rakudo does, so a `NaN` on the right no longer ends up in `$x`.
- `[[&m]]`, where `&m` is `&[max]` or `&[min]`, folds its operands pair by pair.
- A number with a role mixed in is ordered by its number beside a number and by its string beside a string, in `max`, `min`, `minmax`, `sort` and `cmp`.
- The literal arguments that a `*%h` or `*@a` holds are refused as targets when the method is called by a computed name (`$obj."$name"(:a(1))`) or as a hyper call, and when the hash is reached through an element (`@q[0] = %h; @q[0]<a>++`) (#25400).
