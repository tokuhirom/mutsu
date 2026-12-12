# A nested BEGIN reads a literal constant of its scope

`{ my constant b = 7; BEGIN say b }` printed `b`. The parse-time loader
reached a literal term constant only at the unit's top level, so it declined a
nested `BEGIN` that named one of its own scope. The `BEGIN` then stayed in the
prologue, which ran away from the block and saw the bareword. The scope table
now notes such a constant with its value. A nested `BEGIN` reads that value at
parse time, as rakudo does, and its replay leaves nothing for the constant
(#20758).
