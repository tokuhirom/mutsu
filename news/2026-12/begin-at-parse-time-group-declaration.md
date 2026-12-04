# A parse-time BEGIN may declare a group of variables

A bare `BEGIN my ($a, @b) = EXPR` of the program waited for the BEGIN-time
prologue, and so did every compile-time effect after it (#20166). The same
held for any `BEGIN` whose body made a list assignment. The lowering compiles
a list assignment to a call of an internal helper, which the closedness scan
took for an unknown routine.

It now runs at parse time, as `BEGIN my $x = EXPR` already did (ADR-18342
D5). Each of its variables is declared in the unit with the value the
`BEGIN` left in it, an array element with the elements. A group with a hash
or code element (`BEGIN my (&plan, &ok) = ...`) still waits for the
prologue.
