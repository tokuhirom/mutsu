# Exported `our` variables in nested scopes, body types of nested classes, coerced `is rw` parameters

Fixes for #25995:

- A module's exported `our` variable that a block, a routine or an `EVAL`
  imports is one container for both sides. An assignment of a whole array or
  hash refills it in place, and so does a store in a module file without a
  package declaration.
- An `our sub` of a class that stands in a routine, a closure or a loop means
  the `my` types of the class body, not the file's of the same name.
- A named `is rw` or `is raw` parameter and the parameter of a `for` loop with
  a coercion type bind the converted value, immutable, and leave the variable
  or element as it is.

Found in review: `my @l := @a` in a routine of a module, `@a` being the
module's own, no longer rebinds the `@a` of the program that called it.

In a module file without a package declaration whose `our` variables a block or
a routine imports, a sub's `temp` and `let` are undone at the end, and its
stores to an element, `++` and `+=` reach the variable.
