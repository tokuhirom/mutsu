# Binds to a routine, a block or a core term are refused, and `@x is copy` checks its argument

Several things Rakudo refuses are refused now, or with Rakudo's error (#24380):

- `f := 3`, where `f` is a routine, ran silently. It is
  `X::Syntax::InfixInTermPosition` now. `pi := 3` and `True := 3` are
  `X::Bind::Rebind`, and `{ 1 } := 3` is `X::Bind`.
- `sub f(@x is copy)` took any value and made an array of it. It takes a
  Positional only, in methods as well.
- The first pass of `repeat while COND -> @x { }` passes `Mu`, which an array
  parameter, a typed one or a second parameter does not take.
- Two private methods of one name are refused also when they are `multi`.

`%x is copy` makes a Hash of a Pair, and `@a.ASSIGN-POS(0, 6) = 8` assigns the
element. A call that passes a `buf8` variable to an `@` parameter is no longer
refused before the program runs.
