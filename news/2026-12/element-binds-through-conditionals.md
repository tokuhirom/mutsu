# Element binds through conditionals, and operators of `is Mu` objects

- `%h<k> := Any // $y` binds the variable `$y`, as `my $x := Any // $y` does.
  Before, the element held a read-only copy of its value. The same goes for
  `||`, `&&`, `or`, `and`, `^^` and `(COND ?? $x !! $y)`.
- `my Int $n := 3; my &c = { $n := "x" }` is refused when the block runs, and
  so is a rebind of `state Int $n := 3`.
- `cmp`, `eqv`, `before`, `min`, `sort` and prefix `~` refuse an object of a
  class that is no `Any` (`class M is Mu { }`), as `==` and `+` did. A
  `multi infix:<cmp>(M $a, $b)` of the program is called for one.
- `@a[0,;1]` and `@a[0;1,]` answer a list, for the comma makes one.
- `lazy 0, 1 X+ 2` and `eager 0, 1 X+ 2` take the whole list as the left side
  of `X+`.
- `array[$type]` refuses a type that is not native.
