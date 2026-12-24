# `our $x` in a block leaves an enclosing `my $x` alone

- `my $x = 3; { our $x = 5 }; say $x` prints 3. The two were mixed up at the end of a block, a branch or a C-style loop, and a typed or captured `my $x` even shared the package variable's container.
- `our $c++`, `(our $x = 5) + 1` and other uses of `our` inside an expression work on the package variable, so `sub f { our $c++; $c }` keeps counting.
- `&OUR::f()` and `&GLOBAL::f()` call an `our &f` after the block that declared it has ended.
- `our $x := 5` at file scope no longer dies with "Cannot assign to an immutable value".
