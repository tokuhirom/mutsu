# The parser's bareword-term checks no longer reach into the runtime

The parser decides whether a bareword is a complete term or the head of a
listop call. One example is the then-branch of `?? !!`; another is the
matcher of `when`. To decide, it asked four predicates that lived in
`runtime::utils`. Each such call is a lower layer naming an upper one, which
is one of the cycles that keep the crate from being split (#10779).

- `is_known_type_constraint` already lived in `known_types`, so the
  parser's callers now name it there.
- `is_builtin_constant_term` moves to `known_types`.
- `is_known_compound_type` (the `::`-qualified core type names) moves to a
  new leaf module, `known_compound_types`.
- `is_builtin_enum_value` was a second copy of
  `builtin_enum_consts::is_variant` over the same seven core enums. It is
  gone, and every caller asks `is_variant`.

The `check-layer-deps` baseline drops from 62 upward references in 19
files to 51 in 14.
