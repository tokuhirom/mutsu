# Terms, operators and attributes that got lost on the way

Four fixes found by the ecosystem sweep:

- A `term:<name>` routine that a module binds into its `EXPORT` stash is
  found by a sub declared in the importing block. Before, the use died with
  "Unknown function: term:<name>" (#24206).
- `callframe(1).code` of a sub declared in a block is that sub, not the
  routine around the block (#24206).
- An operator declared in a class body or a sub is the one a lazy `Z[op]` or
  `X[op]` calls, also when other code reads the result (#24207).
- An attribute that a trait handler adds with `^add_attribute` stays in the
  class (#24215).
