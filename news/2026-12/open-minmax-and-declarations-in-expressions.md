# Open-ended `minmax`, and declarations inside an expression

- `(2..Inf) minmax (3..4)` is `2..Inf`; the end was 9223372036854775807. A range
  that ends in `*` counts as one that ends in `Inf`.
- `Deprecation.report` names a method of a lexical class by the class's name,
  and a method composed from a role by the role.
- `$($/)`, `$($!)` and `.item` of a variable that `is default(Nil)` are `Nil`:
  they are the variable's own container, not a new one.
- A `sub` declared in a closure reads and writes that closure's variables of any
  type when it is called from a block that runs later:
  `my &f = -> Bool $v { my sub get { $v }; my &g = { get() }; &g }; f(True)()` was
  `Any`. So were an untyped `is copy` parameter and a parameter given `Nil`.
- `(my %x is SetHash = <a b c>)` as part of an expression holds the three
  elements; the list was read as keys and values. The same for `BagHash`,
  `MixHash`, `Set`, `Bag` and `Mix`.
- `(my Int %h{Int} = 1 => 2)` as part of an expression keeps the key type; the
  keys became strings.
- `(constant @L = 1, 2)` as part of an expression is a List, not an Array, and
  `(constant %M = a => 1, b => 2)` a Map.
- In 6.e the `BUILD` and `TWEAK` of the roles that a role does run in Rakudo's
  order, the last one first.
- That order is now the one `.^mro(:roles)` lists, turned round: a role reached
  by two ways runs once, and the `TWEAK` of a role with type parameters no longer
  runs before those of the roles it does.
