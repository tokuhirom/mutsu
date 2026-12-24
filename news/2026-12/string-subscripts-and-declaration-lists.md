# String subscripts of `[ ]` and lists that start with a declaration

- A write through `[ ]` takes a string subscript as a number: `@x["1.5"] = 1`
  stores into `@x[1]`, and `%h["a"] = 1` or `@x["b"]++` dies with
  `X::Str::Numeric`. mutsu reported an index out of bounds, or stored `a` as a
  key (#23434).
- `sub f { my $x, 5 }` answers `(Any, 5)`, and `sub f { my ($x, $y) }` answers
  `(Any, Any)`. Only the last item was returned.
- `try { my $x = 1 }` and a body with a `CATCH` answer the variable (or sub, or
  class) declared last; they answered `Nil`.
- `@x[1.5]:kv` reports the element `@x[1]`, under the key as written; it
  answered `()`. So do `:p`, `:k`, `:v`, `:delete:p` and `:exists:kv`.
