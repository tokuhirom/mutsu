String matchers now compare an enum value's string form. For example,
`enum State <Unknown Allowed>; State::Allowed ~~ 'Allowed'` is true.
This applies to `Str.ACCEPTS`, `~~`, and `when`. Numeric matchers still
compare the underlying numeric value.
