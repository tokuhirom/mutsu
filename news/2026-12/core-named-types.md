# A class named like a core class is a type of its own

`class Range { ... }` at the top of a file used to take over the core values:
`1..2` matched it and answered its methods. A class or role declared under a
core type's name is now a type of its own, and the core values stay core ones,
as in Rakudo. `CORE::Range` still names the core type.
