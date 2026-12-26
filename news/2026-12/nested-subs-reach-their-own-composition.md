# Nested subs reach the types, role body and candidates of their own scope

- A `sub` nested in a routine with a type capture (`sub outer(::T $x) { my sub
  inner(T $y, *%z) { ... } }`) kept the type of the first call when it had a
  named slurpy or used `callframe`, and refused the argument of a later call.
- A `sub` nested in a role's method that calls a `sub` of the role's body
  read the variables of another class that composes the role.
- A `multi` that a block adds to a family it imported is seen by every call the
  module makes. A routine of the module that uses `callframe`, or takes a named
  slurpy, did not see it.
- A `multi` that a block adds to a family of the program was seen by routines
  outside the block, when the routine was a short one that takes positional
  arguments only. Now such a routine dispatches over the family it was written
  with, as in Rakudo.
