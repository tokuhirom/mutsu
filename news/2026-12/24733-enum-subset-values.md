# Enum members of one value, and subsets of lists and of definite types

- Two enum members of one value are told apart: with `enum E (a => 1, b => 1)`, `b ~~ a` is False, so `when`, `.first` and `.grep` find the member asked for, `a eqv b` is True, and `E(1)` finds the later member. A member with a `Rat` value works as a subscript, a count and an operand of the integer operators (#24733).
- `my P @rows = [1], [2]` with `subset P of Array` holds two arrays instead of dying, as do `Iterable` and a subset of `List` or `Any` (#24733).
- `Nil` resets a variable, an array element or an attribute whose type is a subset of `Int:D`, and such a subset coerces (`P("4")`) (#24733).
- `undefine $x` works on a typed variable: it leaves the type object, or the value of `is default` (#24733).
- A coercion parameter (`E() $x`) finds the `my enum` or `my subset` of its own scope when another one has the same name, and refuses `Mu` (#24733).
