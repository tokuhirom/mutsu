# A `where` clause runs once per call, after the argument count

A call with too few or too many positionals dies before any type check,
coercion or `where` clause runs. A multi call that no candidate takes asks each
candidate's `where` clause once; it used to resolve the call three times over
(#23833).
