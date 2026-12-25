# Substitutions on an assignment, blocks with `$^a` and `@_`, declarations as values

- `($_ = "x y") ~~ s/x/z/` and `(@a[0] = "xy") ~~ s/x/z/` change what the assignment stored into (#23733).
- A block such as `{ $^a ~ @_.elems }` takes the arguments left over into `@_` (#23734).
- `my subset S of Int` and `package P { }` answer their type where a value is wanted, as a class does: in
  parentheses, and as the last statement of a sub, a block or an EVAL (#23735).
