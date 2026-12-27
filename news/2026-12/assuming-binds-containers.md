# `.assuming` passes and holds containers

- With `sub f($n, $x is rw) { $x += $n }` and `my &g = &f.assuming(5)`, a call
  `g($a)`, `g(@a[0])` or `g($o.attr)` writes to the caller's variable, element
  or attribute. It died with "expects a writable container". The same holds for
  `is raw`, for places left open by `*`, for multis and for method objects.
- `&f.assuming($a)` holds `$a` itself, so its calls see a later `$a = 5`, and
  an `is rw` parameter writes `$a`.
- `g(1|2)` threads over the Junction; the primers were passed twice.
- `f(@a[0], @a[1])` writes every element for `*@x is raw`, `**@x is raw` and
  `+@x is raw`; only the first was passed as a container.
- `sub f(+x) { $_++ for x }` writes to the arguments: a `+x` parameter holds
  their containers.
- An element argument of a method object called through a variable, as in
  `my &m = A.^lookup('m'); m($o, @a[0])`, reaches its `is rw` parameter.
