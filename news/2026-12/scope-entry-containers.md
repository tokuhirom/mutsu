# `CALLER::<$x>`, `DYNAMIC::<$x>` and `OUTER::<$x>` give the variable itself

Reading a caller's variable gave its value where rakudo gives its container
(#23955). These now reach the variable:

- `my $q := CALLER::<$x>; $q = 7`, also with `CALLERS::`, `CALLER::CALLER::`, a
  key known at run time and the `$CALLER::x` spelling
- `sub f() is raw { CALLER::<$x> }; f() = 7`, and the same for `OUTER::<$y>`,
  `DYNAMIC::<$*x>` and a plain `$*x`
- `CALLER::<$x>` or `OUTER::<$y>` as an `is rw` argument, the topic of a `for`,
  the value of a `Pair`, an item of a `List`, an element bound with `:=`, and
  before `.VAR`

The declared type of the variable is checked on every such write.

From 6.e on, `DYNAMIC::<$x> = 7`, `$DYNAMIC::x = 7` and `DYNAMIC::{$key}++` write
to the `is dynamic` variable of the caller that has it. They did nothing before.
Binding `DYNAMIC::<$*nope>`, which nobody declares, gives `Nil`.
