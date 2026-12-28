# Assigning to what a method call answered is refused

`$obj.m(1) = 2`, where `m` is not `is rw` and answers a plain value, called the
method again as `m(2)` and reported no error. It now runs `m(1)` once and throws
`X::Assignment::RO`, as rakudo does. Methods that answer a container (`is rw`,
an array or a hash) are assigned through as before.
