# Subs with an arithmetic default run compiled

A sub with a named parameter such as `:$tolerance = 2 * $EPSILON` left the compiled path on every call that omitted the argument. When the default only adds, subtracts, multiplies or divides constants and variables of the routine's own file, its value is now computed first and the compiled body runs.
