# Assignment through an AT-KEY or AT-POS that returns a value

- `$obj<k> = v` on an object whose `AT-KEY`/`AT-POS` is not `is rw`, with no `ASSIGN-KEY`/`ASSIGN-POS`, fails with `Cannot modify an immutable Int (5)`, as do `+=`, `++` and a slice; the store was dropped, reached the object's hash, or replaced the object with a plain Hash.
- `$obj<k>++` through an `AT-KEY` that is `is raw` or `is rw` reaches the container it returned.
