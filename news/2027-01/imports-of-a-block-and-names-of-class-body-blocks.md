# Imports of a block, and the names around a method in a class body's block

Follow-up of the change that gave `use` in a class body its own scope (#26116,
#26165).

- A `use` in the block of a `given`, `with`, `when`, `default`, `do` or `.map`
  is in force in that block only. Before, its names stayed visible behind the
  block, or an outer constant or sub of the same name won inside it.
- A method declared in a block of a class body (`class C { if 1 { my $n = 5;
  method m { $n } } }`) reads the variables and subs of that block, also in a
  role that is composed and next to a `given` in the same body.
- `our sub` in a block reads the block's own `my` or imported constant when an
  outer `constant` has the same name.
- `temp @a` and `let @a` restore an array that was bound to another one with
  `:=`, and the binding itself stays.
- An untyped `my @v` in a routine no longer takes the element type of a typed
  `@v` of the program when a closure assigns to it. (Still open: the same inside
  a `.map` block.)
- The `.raku` of a signature shows the value of a default that is a constant.
- `nqp::decont` gives the plain list for an itemized one.
- An assignment to an attribute in a closure writes to the cell the attribute
  is bound to.
