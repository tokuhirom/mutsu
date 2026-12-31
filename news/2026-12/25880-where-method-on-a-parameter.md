# `where .chars` on a parameter smartmatches

`sub f($x where .chars)` accepts what matches the answer of the method, as
Rakudo does: `f("")` is `"" ~~ 0`, and `f("a")` is refused. It used to ask only
whether the answer is true; `where { .chars }` still does (#25880).
