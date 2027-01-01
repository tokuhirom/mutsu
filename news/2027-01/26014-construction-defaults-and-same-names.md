# Object construction: defaults, same-named attributes, clones and role submethods

Differences from Rakudo found by running 7,000 random classes (#26014).

- `has $.a = @log` shares the array, as an assignment to a scalar does; `@` and
  `%` attributes still copy.
- `is default(...)` is what `BUILD` sees in an attribute nobody has set.
- `.bless` keeps the element type of `has Int @.a = 1, 2` in a class with a
  `BUILD`, and no longer drops the initializer of a private attribute when an
  argument has its name.
- A public attribute of a parent and a private one of a child with the same
  name are two attributes: the accessor of the parent can be assigned to, takes
  the parent's type, and `.clone(c => ...)` changes the parent's one. `is
  required` and definite types of each are checked on their own.
- `.clone(...)` stores an item in a `$` attribute: `$(7, 8)`.
- `role R2 does R1 { method TWEAK {...} }` replaces a `submethod TWEAK` of
  `R1`, and a submethod of a role runs once when a parent class has a method of
  that name.
