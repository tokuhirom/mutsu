# Names stay in the scope they are declared in

Several names were visible outside their scope, or were not found inside it (#25252):

- A `&cb` parameter, a `my &f`, a `constant &f`, an `our &f`, a `sub f` or a
  `my regex r` of a block is no longer in scope around it: `f()` and `&f` there
  are "Undeclared routine" errors at compile time.
- `::('Name')` and `::<Name>` find a type that the class body around a method
  declares with `my`. They answered a `Failure`, or an outer sigilless variable
  of that name.
- `EVAL '$Name'` and `::('$Name')` read the scalar, not a class of the same name.
- `$_` in an attribute's default is the attribute's own initial value, and a
  role body has a `$_` of its own. Both saw the topic of whoever made the object.
