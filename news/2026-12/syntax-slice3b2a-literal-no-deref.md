# `Literal` no longer dereferences to `Value`

Part of ADR-21905 (the parser in its own crate). `ast::Literal` drops its `Deref`/`DerefMut` to
`Value`. Readers now go through five read methods on `Literal` itself (`view`, `as_str`,
`as_int`, `is_nil`, `to_string_value`), or ask for the whole value with `.value()` (80 sites,
all where a function takes a `&Value`). This pins down the read surface that the coming
value-free representation has to answer. Nothing changes at run time.
