# A Date in arithmetic is its day count

`Date.new("2026-01-31") + 1.5` is `61072.5`, as in Rakudo: a `Date` numifies to
its `.daycount`. mutsu used its POSIX seconds in every operator, except when it
stood beside a plain `Int`. `$date + True` and `$date + <1>` move by days now,
and `$date + "abc"` fails. A `DateTime` beside a string, a `Bool` or a `Date` is
its `Instant`, and `$datetime == $number` compares that `Instant` (#24048).

An object that merely has a `year`, a `month` and a `day` is no longer taken for
a `Date`: `~$object` printed a date, `eqv` ignored its other attributes, and
`$object + 1` ignored its `Numeric`.
