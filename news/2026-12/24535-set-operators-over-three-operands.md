# Set operators over three or more operands

`a (^) b (^) c` and `a (-) b (-) c` are one call of the operator with all the
operands, as in Rakudo, where they were computed in pairs:

    bag("a", "a") (^) "a" (^) "a";     # ("a"=>1).Bag, was bag()

- Every operand is read at the highest level among them, in a chain, in a
  reduction (`[(-)]`) and in a call of `infix:<(-)>`.
- The result is mutable when the first operand is. `(|)`, `(&)`, `(+)` and
  `(.)` also keep its class and element type; `(-)` and `(^)` do not.
- `bag("a", "a") (-) Int` is `Set.new("a")`: with a type object on the right,
  `(-)` takes the difference of two Sets.
