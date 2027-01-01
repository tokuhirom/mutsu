# Small closures with captured or own scalars are faster

A block such as `{ $_ + $k }` or `-> $x { $x * $k }`, which computes with its
argument and a scalar of the surrounding code, now runs without setting up a
call frame. This speeds up `.map`, `.grep` and direct calls of such blocks. So do blocks that
keep a value in a scalar of their own, such as `{ my $y = $_ + 1; $y * 2 }`.
The value of a called block that ends in such a variable now has the
variable's name (`f(1).VAR.name`).
