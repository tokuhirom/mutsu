# `our` variables of a module keep their default and type; its constants refuse a store

Three leftovers of #26072, #26074 and #26101:

- `our @u is default(5)`, `our %h is default(7)` and `our Int $e is default(4)` in a module lost
  the default when another compunit, or a routine of the module, used the variable. The package's
  store was written before the trait was applied to the container; the two are now one. Two
  packages that declare a `$e` with a default no longer share the question whether it was set.
- `our Int &e` in a module died while the module loaded, and the refusal of
  `%M::c = a => "s"` named `@_` in place of `%c`.
- An assignment to a module's `constant B = 4` from one of its routines was lost silently. It now
  raises "Cannot modify an immutable Int (4)"; a constant that holds an Array, a Hash or an object
  with a `STORE` of its own takes the value, as in Rakudo.
