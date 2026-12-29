# What the ecosystem sweeps of 28 and 29 December found

The sweeps found 26 distributions that no longer passed all their tests. The causes, as code that
uses no module:

- **Roles.** A role may declare `multi` methods whose parameters differ only in `is rw`, in the
  return type or in the `where` clause of a named parameter. A routine in a role's body can take a
  `::?CLASS` or a `::?ROLE`. `role R['a']` keeps the attributes it shares by name with `role R`.
- **Attributes.** `has ($.a, $.b) is required` applies its traits to every attribute of the list.
  `Attribute.get_value($obj)` is the attribute's container, so it can be assigned to. A role mixed
  into an attribute can override `compose`, and sees which methods the class has by then. An
  attribute with a trait knows its type when the type was imported.
- **Imports.** Two modules can both export candidates of one `multi`, and the same computed
  constant. `use M ()` leaves the names of `M` free. A `proto MAIN` that was not imported no longer
  runs instead of the program. A `proto` in a method's body can be `is export`.
- **Assignment.** A shaped array takes the elements of a `Proxy`'s value or of an array object. A
  hash is filled from the `iterator` of a hash object. An iterable object read from a `$` variable
  is one item. A loop `for @a -> @row ($x, $y)` goes on with the rows pushed meanwhile.
- **Calls.** An `is rw` routine called as the target of an assignment runs its body like any other
  call: a closure in it can change a variable by a mixin. `&[~~].assuming(*, 1..10)` compares with
  the range. `+@a` in a `multi` counts its arguments as the routine does.
- **Text.** `<!name>` in a grammar finds the grammar's own rule before the built-in one. `.trans`
  takes the last of two equal needles. A regex in a class body can interpolate a variable of that
  body when the regex is called from another file.
- **RakuAST.** A node read from an attribute twice is the same node. A slang's action gets
  `… && .<a>:exists` as one application, and may use its operands.
