# `%!h{$k}++` and `for @a { ...f($_)... }` stay in compiled bodies

Two common forms left a hot method's compiled body, so the call ran on a frame:

- `%!h{$k}++`, `--@!a[$i]` and the like, on an attribute or on the method's own `my %h` / `my @a`;
- a `for @a { ... }` whose body hands `$_` to a method or a sub. `$_` is the element's container there, which the body now
  holds as such: a callee's `is rw` parameter writes to the element, and a store made during the iteration is seen.
