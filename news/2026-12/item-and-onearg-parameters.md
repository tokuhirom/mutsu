# `is item` and `is onearg` on a parameter

`multi f(@a is item)` beside `multi f(@a)` is now taken for an itemized
argument: `f($[1, 2])`, `f($x)`. mutsu refused both traits as unknown. The
trait only settles a tie between candidates that are equally narrow, shows in
the signature and in `Parameter.is-item`, and is refused on a parameter without
an `@` or `%`, as in rakudo.
