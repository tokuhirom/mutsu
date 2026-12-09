# A BEGIN that reaches a package's `our` variable runs at parse time

A `BEGIN` after `class C { our $t }` that reads or writes `$C::t` (or
`@C::a`, `%C::h`) used to be refused by the parse-time loader as reaching "a
variable that is not the unit's". It stayed in the BEGIN-time prologue and,
under ADR-17558 §7.1, held back every later compile-time effect of the unit.

The parser now notes the `our` variables in the body of each package the unit
declares at its top level (`begin_package_ours`). A parse-time `BEGIN` may
reach a plain one by its qualified name. Before the `BEGIN` runs, the loader
creates the stash entry in its static state: an empty `Array` for `@`, an
empty `Hash` for `%`. A scalar starts undefined. The run reaches the entry by
name, as the unit does. When the package's declaration runs, it adopts what the
`BEGIN` left there, or replaces it if the declaration has an initializer.
These are rakudo's semantics (ADR-20414 B1).

Typed and traited `our` variables are still kept in the prologue, and so are
packages nested in a package body. On `t/` and the whitelisted roast, the
BEGINs the loader declines dropped from 86 to 74. Most of the drop is in
`t/rakuast/rakuast-package-our-bindings.t`.
