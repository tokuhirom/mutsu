# A BEGIN after roast's `use lib` runs at parse time

Almost every roast file starts with
`use lib $*PROGRAM.parent(2).add("packages/Test-Helpers")`, and many `t/` files
with `use lib $?FILE.IO.parent(2).add('lib')`. The parser already folds such a
path and applies it to its own search path when it reaches the `use`. Only a
literal path counted as applied, though: these computed ones stayed a
BEGIN-time prologue effect, so every `BEGIN` after them waited for the
prologue (#20166).

A `use lib` whose path the parse folds is now no prologue effect, like a
literal one. A `BEGIN` that reads `$*REPO` after it still waits, since the
prologue is what registers the path there. In `t/control/begin-prologue-static-state.t`
this takes the `BEGIN`s kept in the prologue from 10 to 2.
