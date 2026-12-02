# A routine's own `my @x` no longer overwrites the module's `my @x`

Inside a module, a routine that declares its own `my Int @parts` (or a
`my Str %h`, a `my @parts is default(0) = ...`, a shaped one) wrote the
module's unit-level `@parts` instead of a new variable of its own. The module's
other routines then read the routine's value: `h()` stored 4 elements and
`g()`, which reads the module's `@parts`, saw 4 instead of 2 (#19887).

The env mirror of such a declaration redirected through the unit-scope
lexical store. That redirect is right for an assignment to the module's
variable from a routine that has none of its own. A variable the running
routine declares itself is its own binding, though. The general store, the
array declaration lane and the `is default` trait now skip the redirect for
it. An assignment from a routine without its own `@parts` still writes the
module's variable, and an `our` declaration still writes the package
variable.
