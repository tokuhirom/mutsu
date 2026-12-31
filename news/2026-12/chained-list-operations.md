# Set operators, scans and slices in longer expressions follow Rakudo

Comparing 6,000 small programs that chain list, string and hash operations with
Rakudo found these (#25753):

- `"abc".comb[0..^*-1].List` was empty: a slice up to `*-1` counted a `Seq` as
  empty when a method was called on it.
- `(1 div 0) + ($c ?? 1 !! 2)` answered `NaN`: the test of the conditional
  marked the `Failure` beside it as handled. It throws now.
- `(+)`, `(-)`, `(<=)` and the other set operators read the values of a hash or
  of pairs beside a `Bag` or a `Mix` as `.Bag` and `.Mix` do: an array counts its
  elements, and text that is no number is refused.
- `((1..3), 2).Bag`, `.Set` and `.Mix` take the elements of the Range.
- `my %h = (1, 2).Bag` has the string keys `"1"` and `"2"`.
- `.toggle` answers a `Seq` that is not lazy, so hyper operators, set operators
  and scans take it.
- `[\,]`, `[\~]` and other scans keep the `$` of an array's elements, and
  `[\max]` starts with the largest element of its first list.
- The keys that `Z=>` and `X=>` make, and those of a `Bag` or a `Mix`, lose that
  `$`.
- With three or more operands, `(-)`, `(|)`, `(&)` and `(^)` read a list or a
  hash as a Set first, as Rakudo does: `infix:<(-)>({a => 5}, <c>, bag(<x>))` is
  `Bag(a)`.
- `(my @ = Nil, 1)` holds `Any`, not `Nil`.
