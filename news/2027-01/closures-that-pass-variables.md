# Closures that pass a variable to a call are cheaper to call

A closure that hands a variable to a routine or a code value
(`@fs.map(-> &g { g($x) })`), passes one as a named argument, or sums a list
with `[+]` now takes the same short call path as other small closures. So does
every closure that calls a routine in a file with a `use` statement, which used
to miss that path altogether.
