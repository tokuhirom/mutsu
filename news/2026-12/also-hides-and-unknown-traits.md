# `also hides`, `also is` in a `unit module`, and unknown traits

`also hides TYPE;` works in a class, role or grammar body, and one `also` takes
several traits (`also is A does R;`). In a `unit module` or `unit package`,
`also is TRAIT;` applies the trait to the module; both were reported as an
undeclared routine `also`.

`class C is nosuch(1) { }`, and the same on a role or as `also is nosuch(1)`, dies
with `'C' cannot inherit from 'nosuch' because it is unknown.` when no
`trait_mod:<is>` handles the trait. It was accepted silently.

The `.AST` of a `unit role` says `scope => "unit"` (#23614).
