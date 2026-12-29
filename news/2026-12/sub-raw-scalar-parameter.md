# Calls of a sub with a `$x is raw` parameter are faster

`sub f($x is raw) { ... }` is now called on the same short path as `sub f(\x)`.
