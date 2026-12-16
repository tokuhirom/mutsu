# A sigilless `my \y = EXPR` in a loop body keeps the loop native

A `while` body that declares a sigilless term from a value (`my \y = $i + 1`) used to keep the whole
loop off the native loop kernel, because the kernel did not know two of the declaration's ops: the
constant mark before the store and the term mark around it. The loop was then stepped one op at a
time, about 4.7k instructions per iteration instead of a few dozen.

The kernel now treats both ops as no-ops. The constant mark only steers a store of a container
reference, which the kernel never makes. The term mark writes nothing for a term that no closure,
by-name read or reflective lookup can reach. Any other term mark still declines the loop.
