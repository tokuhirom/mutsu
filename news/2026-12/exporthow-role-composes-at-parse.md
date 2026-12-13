# A role written with a custom declarator composes when its declaration closes

A role declared with an `EXPORTHOW::DECLARE` declarator (or a superseded
`role`) composed only when the unit ran, so every later `BEGIN` of the unit
waited in the BEGIN-time prologue. It now composes at parse time, as rakudo
composes it: the HOW's `compose` runs once, as the declaration closes, and a
later `BEGIN` runs at parse time and sees the role (#20911).
