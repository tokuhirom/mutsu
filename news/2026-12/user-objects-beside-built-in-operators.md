# Objects of user classes beside built-in operators and constructors

- `?$x`, `so $x`, `.Bool` and `Bool($x)` ask the class's own `defined`, as `Mu.Bool` does.
- `.values`, `sum($x)`, `.any`, `.all`, `.Set`, `.Bag` and the set operators read the class's own `list`.
- A class whose plain `method Str` meets the `multi` of a composed built-in role such as `Real` is
  refused ("Cannot have a multi candidate for 'Str' when an only method is also in the package").
- Arithmetic and comparison name the operand that rakudo names when both have no number, also in
  `-« ($x, 1)`, `roots`, `expmod` and `roll`.
- `Rat($x)` and its like report an impossible coercion; `Date.new`, `Version.new`, `Complex.new` and
  `EVAL` judge an object by its methods.
- After `$obj ~~ /.../`, `$/.orig` is the object and `.prematch` and `.postmatch` read its text.
