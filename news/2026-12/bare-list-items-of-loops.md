# `.VAR` and assignment of list items that are no containers

An item of a List, a Range or a Seq has no container unless a variable or an
element of an Array was put there. A sigilless parameter bound to such an item
now is the value itself, as in Rakudo: `for f() -> \e { say e.VAR.^name }`
prints `Int` where it printed `Scalar`, and `e = 3` dies with "Cannot modify an
immutable Int (1)" where it was silently lost.

The same holds for several parameters. In `for @a.kv -> \k, \v { ... }` the
index `k` is a value and `v` is the element, which can be assigned.
