# `max`, `min`, `minmax` and `sort` put NaN last

- `NaN` orders after every other number in the list routines, as `cmp` already
  had it: `(1, NaN).max` is `NaN`, `(NaN, 1).min` is `1` and `(NaN, 1).sort`
  is `(1 NaN)`. It counted as equal to every number, so one `NaN` could also
  leave the rest of a list unsorted (#23280).
