# `map` over one scalar writes back, and more `:=` targets are refused

- `map { $_++ }, $x` writes to `$x`, as in Rakudo; so do `grep`, `first`,
  `map *++, $x`, and an element source (`map { $_ = 7 }, %h<a>`). Before, the
  write was lost with one scalar source and kept with two. `map { ... }, @$x`
  writes to the Array's elements too. A read-only parameter as the source
  refuses the write in `map` and `grep`.
- `:=` to a `constant`, a placeholder (`$^a`), the implicit `@_` or `%_`, or a
  native variable is `X::Bind` at compile time. A native `is copy` parameter and
  a constant without a sigil are `X::Bind::Rebind` (#23413).
