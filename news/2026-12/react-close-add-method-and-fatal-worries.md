# `CLOSE` in `react`, duplicate `^add_method`, and worries under `use fatal`

- A `CLOSE` phaser of a `react` block now runs once when the block ends, also
  after an exception or a `return`. It never ran before (#23973).
- `^add_method`, `^add_private_method` and `^add_meta_method` refuse a name the
  type has already, with `X::Method::Duplicate` for a public method. They used
  to replace the method silently (#23977).
- In the scope of a `use fatal`, a compile-time worry (a useless constant, a
  variable declared twice, a trait given twice) is a compile error, as in
  rakudo; `no fatal` turns that off again (#23972).
