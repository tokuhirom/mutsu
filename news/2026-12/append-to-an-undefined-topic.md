# `.push` on an undefined topic stores the new array

- `.push(5) for @a[0], @a[1]`, `given $x { .push(5) }`, `with $x { } else { .push(5) }`
  and `for $a, $b -> \x { x.push(5) }` create the array in the variable or
  element. The new array used to be lost, or the call died (#24265). A typed
  variable refuses the array.
- `for flat $a, $b { $_ = 1 }` writes to the variables.
- `x =:= @a` in a block that took `@a` as `\x` is True (#24287).
- A `$x .= method` statement before `for [$v,] { $_ = 4 }` no longer makes the
  loop's topic read-only (#24289).
- `for ($v,) -> $x is rw` over a read-only `$v` is an error, not a write to `$v`.

An element of `my Int:D @a` nothing was written to reads as `Int`, also where
a block hands out its container (`-> Int:D @v { @v[0] }(@a)`), and not `Int:D`.
