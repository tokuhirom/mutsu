# A closure in a class body writes the body's variable

`class A { my $v = 1; my &w = { $v = 2 }; w(); say $v }` printed 1: each statement of a class body
is compiled on its own, and the one that declares `$v` did not know that a later one writes it from
a closure. It now prints 2, as in Rakudo, and a method of the class sees the new value (ADR-23781).
