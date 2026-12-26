# A `|c` parameter holds the containers of its arguments

- A block that ends in `c[0]` or `c<a>` answers the argument's container:
  `my &rd = -> |c { c[0] }; rd($x) = 5` writes `$x`.
- A dynamic variable reaches the Capture as its container: `c[0] = 9` in
  `f($*d)` writes `$*d`.
- `$obj.method++` on a value without a container raises `X::Multi::NoMatch`, as
  `f()++` does.
