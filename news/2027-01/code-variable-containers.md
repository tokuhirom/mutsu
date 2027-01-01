# A `&` variable is a container everywhere

`&c` hands out its container as `$c` does: `f(&c)` with a parameter `\x`, `is
raw` or `is rw`, `my $r := &c`, `for &c { $_ = ... }`, `(&c, 1)[0] = ...` and
`k => &c` write the variable, and `&c =:= &d` compares the containers.

`my &c of Int = sub (--> Int) { ... }` no longer dies: it is `my Int &c`, whose
type is `Callable[Int]`.
