# `my ($a, $b) is foo`, `"@Foo::x[0]"`, `:my$x` in a regex, and attribute `where` blocks that die

- A trait after a declared list applies to each of its variables:
  `my ($a, $b) is foo(3)` with a user `trait_mod:<is>`, a role or a class. It
  was "Two terms in a row" (#23635).
- `"@MY::x[0]"` and `"%Foo::map<k>"` interpolate a package-qualified array or
  hash (#23635).
- `:my$x = 1;` in a regex needs no blank before the variable (#23635).
- An exception thrown in an attribute's `where` reaches the caller instead of
  being reported as a failed type check, and the block's `$_` cannot be
  assigned (#23636).
- `my $x is foo` with a class or role `foo` binds the variable to `foo.new`, as
  a capitalized name already did (#23635).
- `list`, `List` and `Array` of a `Set`, `Bag` or `Mix` subclass read the
  subclass's own `pairs` or `list` (#23636).
- The `our` routines of a class are callable when the code around the class
  never runs (#23636).
- `Date.year`, `DateTime.hour` and the other accessors on a type object die as
  in Rakudo instead of answering `Nil`, on a subclass too (#23634).
