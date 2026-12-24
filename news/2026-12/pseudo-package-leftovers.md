# Leftovers of the pseudo packages

- `CORE::` holds the core types and terms (`CORE::<IO>`, `CORE::<True>`,
  `CORE::<Less>`) for `:exists` and `.keys` too.
- `{ $CALLER::x := 5 }` binds the variable around the block, and a bind
  through `CALLER::` or `OUTER::` to a name that does not exist is refused.
- `use strict` and `no strict` hold to the end of their block.
- `infix:<\<=>(1, 2)` parses, and an operator's name drops its backslashes.
- `class`, `role`, `grammar`, `module` and `package` take a `::(…)` name that a
  constant gives (#23576).
