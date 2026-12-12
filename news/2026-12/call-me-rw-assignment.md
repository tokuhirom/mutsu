# Assigning to `$obj(...)` goes through an `is rw` CALL-ME

`$obj('key') = 1, 2` calls `CALL-ME` and assigns to what it returns. mutsu handled a Sub, a Routine and a Method object on the left of such an assignment, but not an object with a `CALL-ME`, so the assignment died with "cannot assign through non-callable value". It now calls `CALL-ME` and writes through the container an `is rw` one returns. A `CALL-ME` that is not `is rw` still refuses with `X::Assignment::RO`.

Hash::MultiValue's `%mv('key') = 1, 2` returns a Proxy whose STORE replaces every value of the key. Its `t/basic.t` now gets past those assignments; it still stops later, at `flat @pairs».invert` (#21252).
