# A user BIND-KEY gets the container of a captured outer variable

An element bind `%obj<k> := $b` on an object with a user `BIND-KEY` or
`BIND-POS` now hands the method `$b`'s container when the bind runs in a
closure or sub and `$b` is an outer lexical. The variable has no slot in the
inner frame, so the bind promotes its env entry to a shared cell, the same way
a captured dynamic or topic is promoted. A later `$b = ...` in the declaring
frame shows through the object, and a write through the object reaches `$b`.

ArrayHash 1.0.0 now passes all three of its test files, as on rakudo (#21072).
