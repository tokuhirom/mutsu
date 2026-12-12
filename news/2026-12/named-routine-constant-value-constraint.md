# Named routines reflect a constant value constraint

A named routine whose parameter type names a constant bound to a value
(`my constant P = C[Int]` where `C.^parameterize` returns an instance) now
reports that value's class as `Parameter.type` and the value itself as the
first entry of `.constraint_list`, like closures already did. The value is
resolved in the declaring scope by the routine's in-sequence registration
and kept on the routine's cell, so `.signature` asked from another scope, or
of a routine mentioned before its declaration ran, sees it too. (#21092)
