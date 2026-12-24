# Read-only parameters refuse every write

A parameter without `is rw`, `is copy` or `is raw` now refuses writes that were silently accepted before:

- `sub f($x) { $x := 9 }` is the compile-time error `X::Bind::Rebind`, for a parameter of any sigil and of any block or routine, and for a sigilless name (`my \x = 3; x := 4`). A signature literal may still name one: `sub f($p) { :($p) := \(4) }`.
- `$x ~~ tr/a/b/`, `temp $x = 3`, `let $x = 3` and `for $x { $_ = 3 }` die for any read-only parameter.
- A parameter of `if`, `else`, `while`, `repeat` and an unpacking `for` (`for @pairs -> ($x, $y) { }`) also refuses a list assignment, `s///`, and a write through another name (`my $z := $x; $z = 3`).

A read-only mark also ends with the `do` or `try` block it belongs to: `my $x = 1; try { my $x := 5; die }; $x = 3` no longer dies.

An `await` inside a closure that was called with a literal, or that has a typed parameter, no longer holds a thread while its task waits.
