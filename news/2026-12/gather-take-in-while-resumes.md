# A `take` in a `while` or C-style `loop` body suspends at the take

A lazily pulled `gather` is suspended at a `take` and resumed later. A `for`
loop body resumed right after the take, but a `while`/`until` or C-style
`loop` body could only be re-entered from its condition, so the suspension
was deferred to the end of the iteration: the statements after the `take`
ran before the consumer saw the value. Getopt::Std's option loop
(`take $opt => $x; $x = ''`) therefore handed its consumer an empty value for
`--help`.

The condition-driven loops now record the take's body position and operand
stack in their resume marker and continue there, as a `for` body does; only
a `take` in the condition (or a C-style step) still waits for the iteration
boundary. Getopt::Std passes all its tests (#21421).
