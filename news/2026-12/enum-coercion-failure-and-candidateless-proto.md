# Enum coercions, IterationBuffer lists and protos without candidates

- A coercion into an enum that has no such value (`E(Str) $e`, `my E(Int) $e = 7`, a return type, an attribute) answers a `Failure` with `X::Enum::NoValue`, as `E(7)` does; it threw `X::Coerce::Impossible` or kept the value.
- The methods of `Any` that read `self.list` (`.reduce`, `.reverse`, `.pairs`, `.join`, ...) see an `IterationBuffer` as one item.
- `.reduce` of a list with one element or none calls a routine or block of the program with those arguments, which refuses them when it needs two.
- A class whose `proto method m(|) {*}` has no `multi` refuses a call with `X::Multi::NoMatch`, even over a parent's or a role's method of the name.
- `$obj.x = "5"` converts for a `has Int() $.x is rw`, and an assignment to an accessor no longer throws the `Failure` it stored.
- A `multi` candidate with a coercion type is chosen by the argument's type, even when the conversion then fails.
