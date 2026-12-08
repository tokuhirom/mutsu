# `R.new` after `class S is R`

A class header `class S is R` (an `is` of a role) puns the role, and mutsu
registered an attribute-less stand-in class under the role's own name for
it. A later `R.new` found that class and constructed through it, without
the role's attribute definitions: `R.new(items => (1, 2)).items` kept the
List instead of `[1, 2]`. The stand-in is now marked, and `R.new` sets it
aside while the role's real pun builds the object, then puts it back (#20516).
Giving the stand-in the role's attributes instead would have made the
container trait (`my @a is R`) take it for a real class without the role's
methods.

Getopt::Advance builds its messages as `ContextProcessor.new(contexts => [...])`
next to `class SaveContextProcessor is ContextProcessor`, and every option
failed with "No such method 'success' for invocant of type 'Array'".
