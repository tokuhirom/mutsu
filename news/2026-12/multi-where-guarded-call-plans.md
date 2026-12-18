# A multi method with `where` candidates runs from call plans

A call of a multi method whose candidates differ by `where` clauses
(`multi method m(Int $x where * > 0)` beside `multi method m(Int $x)`) used to
resolve in full on every call. The `where` plan (#22467) had already cut the
ranking, but each call still ran the full nominal and `where` match of every
candidate on the path, and the winner then took the general binder. That was
~24k instructions per call, against ~3.5k for a multi that dispatches on types
alone.

Such a winner is now planned like any other call (ADR-15737 D1b). The `where`
checks that chose it become its guard: a short list of the candidates the
dispatch checked and how each check came out. A replay first evaluates the
guard, and evaluating it runs no code: each clause is a comparison with an
`Int` literal, answered by `where_int_predicate`. Each argument type key keeps
up to four plans, newest first, so a call site whose winners alternate replays
each of them. A call that no guard covers takes the full dispatch, which plans
the winner it reaches.

The winner's own `where` clause is part of its guard, so the lean and slot
frames bind its parameters without checking the clause again.

A guarded plan carries no method kernel, because the kernel arms replay on the
type keys alone. A clause that is a block, a regex, or anything other than an
`Int` literal comparison keeps the full dispatch, as does any program that
declares a user infix operator.
