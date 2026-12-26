# More operators thread over a Junction

`"x" x (1|2)` is `any("x", "xx")`. The operators `x`, `xx`, `gcd`, `lcm`, `+&`,
`+|`, `+^`, `+<`, `+>`, `~&`, `~|`, `~^`, `cmp`, `coll`, `unicmp`, `before`,
`after`, `=~=`, `(==)`, the range operators and `prefix:<^>` run once for each
eigenstate, as in Rakudo; they read the Junction as one value. `min` and `max`
choose by the threaded comparison, and `!%%` is a single `Bool`.
