# `$P::q` means the `P` of the scope that wrote it

- `$P::q`, `P::q()` and `P::I` in a sub, method, closure, parameter default or
  `map` block mean the package `P` declared around that code. When the calling
  scope declared a `my package P`, they read and wrote that one (#24689).
