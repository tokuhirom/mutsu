# A module's private `multi` operators work in the module

A `multi` operator that a file without a `unit module` does not export threw
"Two terms in a row" (or "Unknown prefix operator") when the file's own code
used it:

    # Foo.rakumod
    multi infix:<zz>(Int $a, Int $b) { "$a-$b" }
    sub f($x, $y) is export { $x zz $y }

- `f(1, 2)` is `1-2`. The importer still does not see the operator.
- An import, a plain `sub` or a `proto` of the same name in the program neither
  replaces the module's private candidates nor clashes with them, for operators
  and for ordinary routines: `use Foo; sub helper($x) { … }` threw
  "Redeclaration of routine" when `Foo` had a private `multi helper`.
- `EVAL` in a method of a role knows the `multi` operators of the role.
