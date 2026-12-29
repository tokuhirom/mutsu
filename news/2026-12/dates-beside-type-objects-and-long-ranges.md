# Dates, durations and instants beside other values

- `Date.new(1, 1, 1) .. Duration.new(1e3)`, a range that is walked by `.succ`
  for a long time or for ever, is now read on demand: `.head(3)` answers at once.
- `Date.new(2020, 1, 1) + Int` warns and goes on, as with any other undefined
  operand. The type object `Duration` counts as `Duration.new(0)`; `Instant`,
  which cannot be made from nothing, is refused.
- `^DateTime.new(0)` ends at an `Instant`. `abs`, `mod` and `.polymod` keep an
  `Instant` or a `Duration` what it is.
- `Instant.from-posix-nanos` works, `Date.clone` on the type object is an error,
  and `Date.new(Any)` or `DateTime.new(Int)` throw `X::Multi::NoMatch`.
- `Instant cmp Str` compares the texts, `$date.IO` uses the formatter, and
  `Date ... DateTime` goes in the direction that `cmp` gives (#25449).
