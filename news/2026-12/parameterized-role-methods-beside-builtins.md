# A parameterized role's method before the built-in one

- With `role R[$n] { method keys { ... } }`, `R[5].keys` calls the role's
  method. Methods named like a built-in one (`sum`, `elems`, `list`, `keys`,
  `values`, `pairs` and others) were answered by the built-in, while `R.keys`
  of a role without parameters was right.
