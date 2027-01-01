# Types of package variables, constants of modules

- The routines of a loaded module could write its constants:
  `constant $k = 9; sub f is export { $k++ }` changed `$k`. They are refused now,
  as they already were in the file that declares the constant.
- `module M { our Str @d }; @M::d = 1, 2` checks the type of the elements.
- A module with `our Int $e;` could not be loaded ("expected Int but got Any").
- `my Hash[Int] %n; %n{"a"; "b"} = 1` makes the missing level a `Hash[Int]`, so a
  later store into it is checked.
- `{ $_[0] }` called with a Hash answers the Hash, as `%h[0]` does, and
  `{ $_[1] }` is refused as out of range.
