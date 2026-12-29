# `Any:U` parameters and a `my sub` in a loop cost what their plain forms do

A sub with an `Any` or `Mu` parameter that carries `:D` or `:U` takes the same
short call path as one without the smiley (#24337). `Empty` and a `Failure`,
which are objects, are now refused by every `:U` parameter.

A `my sub` declared in a loop body or another nested block of a routine is no
longer registered again on each pass, when it reads none of the block's
variables (#25159). It also stays inside its block: a unit-level routine called
from there keeps calling the unit's sub of that name, where it called the
block's.
