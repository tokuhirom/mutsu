# A top-level subset is made at parse time

`subset Big of Int where * > 2; BEGIN say 3 ~~ Big` left its `BEGIN` in the
BEGIN-time prologue: the parse did not make the subset. A plain, unexported
subset of the program's top level whose base type resolves and whose `where`
reaches nothing of the unit now composes when the parse reaches it, as rakudo
makes it, so a later parse-time `BEGIN` reaches it. The unit's own
declaration registers the same subset again (ADR-20414, #20166).
