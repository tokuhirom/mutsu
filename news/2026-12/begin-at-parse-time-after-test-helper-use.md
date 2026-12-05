# A `Test::` helper module loads at parse time

A `use` of a `Test::`-namespaced module, such as roast's `Test::Util`, was
left to the mainline. Every top-level `BEGIN` after it then waited for the
BEGIN-time prologue too (#20166). Roughly three hundred roast files start
with `use Test::Util`, so this one rule held back many of the remaining
refused BEGINs.

Such a module now loads at parse time like any other module, and only `Test`
itself stays special. The special case #20293 added for slang-activating
`Test::` modules is gone with it.

Two bugs were blocking this, and both are fixed:

- A Junction argument to a block sub skipped autothreading (#20303).
- `::('@a')` yielded a shared array as one item (#20305).

Both depended on whether `Test::Util` had loaded.
