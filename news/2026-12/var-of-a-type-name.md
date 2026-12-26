# `Int.VAR` is `Int`

`.VAR` on the name of a type (`Int.VAR`, `W.VAR`), on an enum's value and on a
type capture answered a `Scalar`, as if there were a variable. It now answers
the type itself, as in Rakudo. `Array[Int].VAR` no longer dies.
