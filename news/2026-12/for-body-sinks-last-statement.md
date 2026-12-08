# A sunk `for` body sinks its last statement next to `CATCH` and through `&?BLOCK`

A `for` loop in sink context sinks the last statement of its body, so a lazy
`.map` there runs. mutsu did that only for a plain inline body: a body with a
`CATCH` or `CONTROL` phaser kept its tail's value inside the implicit try
region and discarded it unsunk, and the block a body becomes for `&?BLOCK`
returned its tail instead of sinking it, so a recursive walk written
`.map(&?BLOCK)` stopped after one level (#20450).

A block with a handler whose value nobody takes now compiles its tail as an
ordinary, sunk statement (`compile_implicit_try_sunk`), and a sunk loop's
`&?BLOCK` block ends in `Nil`, as rakudo sinks that tail statically.
Concurrent::File::Find's directory walk is both: the tail of a `for` body
with a `CATCH`, recursing through `.map(&?BLOCK)`.
