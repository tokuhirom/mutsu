# A `&` variable is a container everywhere

`&c` hands out its container as `$c` does: `f(&c)` with a parameter `\x`, `is
raw` or `is rw`, `my $r := &c`, `for &c { $_ = ... }`, `(&c, 1)[0] = ...` and
`k => &c` write the variable, and `&c =:= &d` compares the containers.

`my &c of Int = sub (--> Int) { ... }` no longer dies: it is `my Int &c`, whose
type is `Callable[Int]`.

A subscript that lists positions calls the code in a variable: `my $i = * - 1;
@b[$i, 0]` and `@b[($i, 0)] = 7, 8` read and write the last element.
