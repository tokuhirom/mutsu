# Element stores through accessors, calls and conditionals are not lost

- `$obj.buf[0] = 7`, `f()[0] = 7` on a `Buf`, `f()[*-1] = 7`, `f()[1..*] = …`
  and `f[0] = 7` (a call without parentheses) stored nothing, without an error.
- `(1 ?? $x !! $y)[0] = 5` and `($a // $b)<k> = 5` reach the chosen variable.
- `$x[0]++` steps `$x` when it holds a number or a string, as `$x[0] = 5`
  assigned it already; `$obj.attr[0] = 5` assigns an rw attribute.
- A store into a value that has no container (`f()[0] = 5` where `f` returns
  `42`, `f()<a> = 5`) is refused instead of ignored.
- `$obj.a{1} = 5` on an Array attribute and `$obj.h[1] = 5` on a Hash attribute
  are refused as in rakudo. The bracket used was not told apart before when the
  index was an integer.
