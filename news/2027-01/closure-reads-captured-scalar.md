# Small closures that read a captured variable are faster

A block such as `{ $_ + $k }` or `-> $x { $x * $k }`, which computes with its
argument and a scalar of the surrounding code, now runs without setting up a
call frame. This speeds up `.map`, `.grep` and direct calls of such blocks.
