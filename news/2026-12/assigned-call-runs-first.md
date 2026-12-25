# The call on the left of an assignment runs before the value

- `f() = g()`, `$code() = g()` and `$obj.m = g()` call `f` (or `m`) first and
  then evaluate the right side, as Rakudo does. When the call dies, the right
  side is not evaluated.
- `sub f { @a }; f() = 3, 4` stores into `@a` without `is rw`: the array is a
  container of its own.
- `%h{%k}` that ends a block or is an argument is a slice by the pairs of `%k`.
