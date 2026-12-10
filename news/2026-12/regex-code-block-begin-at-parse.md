# A regex code block's BEGIN runs at parse time

A statement-form `BEGIN` in a regex code block (`/ a { BEGIN ... } /`, a
grammar token's block) was the last nested `BEGIN` shape the BEGIN-time
prologue still kept: the code block is parsed apart from the unit, as a
fragment, and a fragment's `BEGIN` never ran at parse time.

The fragment of a block nested in the unit now keeps the unit's parse-time
state and opens a scope of its own, so its `BEGIN` runs at parse time like
any other nested one (#20166). The parser may read the same regex literal
twice while it backtracks over the expression around it, so each such
`BEGIN` is remembered by its unit offset and runs once.
`t/control/begin-prologue-nested-positions.t` now keeps no `BEGIN` in the
prologue.

This landed once a grammar token's `INIT` ran among the unit's INITs
(#20864); before that, a declined parse-time attempt left that `INIT`
reaching another container.
