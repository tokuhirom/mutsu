# A nested BEGIN reaches a typed array or hash of its block at parse time

A `BEGIN` inside a block or a routine that used a typed array or hash of that
scope (`{ my Str @a; BEGIN @a.push("x") }`, `my Int %h`) used to stay in the
BEGIN-time prologue. It now runs when the parser reaches it (ADR-20414): the
variable starts as an empty `Array[Str]` / `Hash[Int]`, a store of the wrong
type fails while the program is compiled, and what the `BEGIN` leaves is the
variable's static value, which every call of a routine shares, as on rakudo.
