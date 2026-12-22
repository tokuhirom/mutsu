---
type: perf
---
A typed `%` or `@` attribute (`has Node %.children`) now resolves its element type once, when the class is composed, in the scope that declares the class (ADR-21102 Amendment 1, #22885). A store into the attribute and `.new(children => ...)` check each element against that recorded type and remember the answer per element class, instead of looking the name up again in the storing scope. `$node.set-children(%h)` on a package class costs 13.8k instructions instead of 16.5k, and `.new` 8.5k instead of 10.9k.

This also fixes two wrong answers: a caller of `.new` that binds the type's name to another class no longer changes the check, and two `my class LNode { has LNode %.kids }` declared in different blocks no longer accept each other's instances (#22997).
