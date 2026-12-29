# An infix at the start of a parameter default

In `sub f($a == 3)`, the first equals sign starts a default expression.
mutsu now points to the second equals sign and reports the infix where
a term was expected, as Rakudo does (#25208).

After a hash subscript such as `%h{"a"} ++;`, the parser now reports
the missing operand of the second plus sign. It previously treated the
closing brace of the subscript as the end of a block.
