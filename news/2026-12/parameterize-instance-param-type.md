# A parameter typed by a `^parameterize` value binds like rakudo's

A parameter typed `C[T]`, where `C`'s `method ^parameterize` returns an
instance rather than a type object (JSONHound's `Either[Short, Long]`), is now
`C $x where VALUE`, as on rakudo: `Parameter.type` is the value's `.WHAT`,
the value is the first `.constraint_list` entry, and binding checks the
nominal type (which a class with `:call_accepts` type checking answers
itself) before it smartmatches the value.

A block's `C[T]` types are evaluated when the block is created, in the scope
that declares it, so a lexical `my subset` named as a type argument is the
subset's own type object even when another unit reads the block's
`.signature`. `Parameter.raku` renders any post-constraint, a `where` clause
or a nominalized subset included, as `where { ... }` (#20664).
