# A nested class reads its own `our` variables

In `class A { our $x = 1; class B { our $x = 2; method x { $x } } }`,
`A::B.x` gave 1, the outer class's variable. It now gives 2, and a method writes
its own class's variable too. Attribute defaults follow the same rule, and
`$?PACKAGE` in one is the class instead of the package around it (#25054).
