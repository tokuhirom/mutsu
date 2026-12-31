# `%!h{$k}++` and `for @a { ...f($_)... }` stay in compiled bodies

Two common forms left a hot method's compiled body, so the call ran on a frame:

- `%!h{$k}++`, `--@!a[$i]` and the like, on an attribute or on the method's own `my %h` / `my @a`;
- a `for @a { ... }` whose body hands `$_` to a method or a sub. `$_` is the element's container there, which the body now
  holds as such: a callee's `is rw` parameter writes to the element, and a store made during the iteration is seen.

A method that is the only one of its name and has a `where` clause comparing the argument with an Int
(`$x where * > 0`, `where { $_ > 0 }`, `Int $x where $x > 0`) now replays its call plan with that comparison as the
plan's guard, as the winners of a multi already did. It used to take the full binder on every call. The spellings with
a block or the parameter's name are answered without running code for a multi's candidates too. Other clauses
(`where .chars > 2`) still run as code in the full binder.
