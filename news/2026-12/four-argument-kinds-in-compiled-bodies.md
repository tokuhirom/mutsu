# Routines called with up to four sets of argument types stay compiled

A hot routine has a compiled body for the types of its arguments. It could have
two of them, so a block over a mix of `Int`, `Rat` and `Num` left its compiled
form at every element of the third type. It can now have four. A routine
that only ever sees one set of types uses no more memory than before.
