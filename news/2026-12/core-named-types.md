# A class named like a core class is a type of its own

`class Range { ... }` at the top of a file used to take over the core values:
`1..2` matched it and answered its methods. A class or role declared under a
core type's name is now a type of its own, and the core values stay core ones,
as in Rakudo. `CORE::Range` still names the core type.

The types and `our` variables such a class declares are found as in any other
class (`Order::Item`, `$Range::count`), and so are the ones a `my class`
declares: its methods can write `my Item $x`, and `C::value` names a value of
an enum in it.
