# Routines of an `EVAL` see the variables around the call

A sub or a module declared in an `EVAL` string, and an `EVAL` inside that
string, read and write the variables of the code that called `EVAL`, also when
the call is in a `start` block or the variable is a sigilless `\x`. They used
to be `Any`.

A type or an enum key declared in a block now hides a constant or a sigilless
name of the same spelling around it until the block ends (#24254).
