# A top-level enum is made at parse time

`enum E <a b>; BEGIN say b.value` left its `BEGIN` in the BEGIN-time
prologue: the parse did not make the enum, so the `BEGIN` named a value it
could not reach yet. A plain, named, unexported enum of the program's top
level whose values reach nothing of the unit now composes when the parse
reaches it, as rakudo makes it. A later parse-time `BEGIN` reaches the enum's
type and its values, and the unit's own declaration registers the same enum
again (ADR-20414, #20166).
