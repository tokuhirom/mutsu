# `sprintf` star widths take a Str, a fraction or a negative count

A `*` width or precision in a `sprintf` format now takes its count from the
argument's numeric value:

- a Str is numified (`sprintf('%-*.*s', "2", "2", "trAce")` gives `tr`);
- a fractional count truncates;
- a negative width left-justifies, as in rakudo;
- a negative precision is refused with `X::Str::Sprintf::Directives::BadType`.

Before this change, a Str count was read as 0, so the field came out empty.
A negative width turned into a huge unsigned pad, and the call never
returned. LogP6 passes its `%level{length=N}` option to `sprintf` as a Str, so
it rendered every level name as an empty string. Its `t/00-grammar.t` and
`t/00-writer.t` now pass (#21639).
