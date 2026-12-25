# The argument of a variable's `is default` is evaluated once, at compile time

`my $a is default(EXPR)` now evaluates `EXPR` when the program is compiled, as
Rakudo does (#23988):

- `constant C = 7; my $a is default(C); ENTER { $a = 42 }; say $a` prints `42`:
  the declaration no longer undoes what the `ENTER` assigned.
- `sub f { my $a is default(rand); $a }` gives the same number on every call.
- `my $v = 3; my $a is default($v)` has no value to take yet, so `$a` is `Any`.

An argument that names a type parameter, a type capture, `::?CLASS` in a role, a
sigilless variable, `self`, or something of an enclosing `module` or unfinished
class is still evaluated where the declaration runs.
