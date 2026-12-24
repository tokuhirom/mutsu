# Radix literals, `« »` words and quote adverbs follow Rakudo

One reader (`crates/mutsu-syntax/src/numeral.rs`) now turns text into a number
for `Str.Numeric`, `val`, `<...>` words, `:16<...>` and `:16($text)`, so they
accept the same forms and report the same errors.

- `parse-base` answers an unhandled `Failure` for text that is no number,
  instead of throwing.
- An interpolation belongs to its word: `«{ f("a b") }»` and `«%h{ "a" }»` are
  no longer cut at the blanks inside. A quoted word that is a number becomes an
  allomorph, and `«$empty x»` is just `x`.
- `q:v<1>` makes an allomorph, and `Q:qq<...>` interpolates closures.
- Unknown quote adverbs, a second `:q` / `:qq`, and regex adverbs that do not
  fit `m`, `rx`, `s` or `S` are refused at compile time with Rakudo's message.
