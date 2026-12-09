# The NQP cursor protocol is answered by `Match`'s method-table rows

`!cursor_init`, `CURSOR_MORE` and `MATCH` are rows of `Match` instead of a
name list the dispatcher, `.^lookup` and the method-value call path each
consulted. One entry answers them, together with `make`, for any receiver of
the `Match` family (a match, a grammar cursor, a `Match` subclass instance,
the type object of `Match` or of a grammar), and `.^lookup` asks the table, so
`G.^lookup("make")` now finds `make` on a grammar as rakudo does
(ADR-11276 §9.227).
