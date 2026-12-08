# A nested BEGIN reaches a typed scalar of its block at parse time

A `BEGIN` inside a block or a routine that read or wrote a typed scalar of
that scope (`{ my Int $x; BEGIN { $x = 5 } }`) used to stay in the BEGIN-time
prologue. It now runs when the parser reaches it (ADR-20414): the variable
starts as a Scalar holding its type object and constrained to its type, as on
rakudo, so a store of the wrong type fails while the program is compiled, and
what the `BEGIN` leaves is the variable's static value.

So `{ my Int $x; BEGIN say $x.raku }; 1 +;` prints `Int` before reporting the
syntax error. The type must be a core one for now; a scalar typed by a class
of the program, and typed arrays and hashes, still keep the `BEGIN` in the
prologue.
