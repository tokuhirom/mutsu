# A later BEGIN can call a code variable from an earlier BEGIN

A bare `BEGIN my &f = ...` now leaves its code variable in the program's
parse-time unit pad for later `BEGIN` blocks. Both `f(...)` and `&f(...)`
can call it while the rest of the unit is still being parsed, including when
the callable captures another unit-pad variable. The declaration remains
visible to the unit at run time.
