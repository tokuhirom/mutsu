# Slices, scans and allomorphs that agree with Rakudo

- A range slice of a value that is no list reads every place it names:
  `$i[^2]` throws `X::OutOfRange`, where it answered `(5,)`. `$i[0..*]` still
  stops at the end.
- An allomorph is a list of one value under every subscript: `<42>[0]:k`,
  `<42>[*]`, `<42>[0;0]`. `<42>{0}` is refused as `42{0}` is.
- `[\notandthen]` ends at the first defined value, and `[\==] ()` is `(True,)`.
- `+^NaN` and `+^Inf` throw instead of giving a number.
- `(^True).raku` is `^True`.
