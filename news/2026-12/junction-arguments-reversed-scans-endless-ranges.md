# Junctions in variables, reversed scans and endless ranges as in Rakudo

About 10,000 small programs with metaoperators, sequences, ranges, junctions
and smartmatches were compared with Rakudo. What changed:

- `my $j = 1|2; f($j)` threads over the junction as `f(1|2)` does, also in a
  sub that calls another one, and an `is raw` parameter no longer overwrites
  `$j`.
- `[\R-]` and the other reversed scans fold in the right order, `»but«` mixes
  in, and `...` steps in the right direction towards an end of another type.
- A range from `NaN` to something else is empty. A range without an end is
  `Inf` as an operand, gives `Nil` for `.pick` and `.roll`, a failure for
  `.rand`, and `(*..5).reverse` counts down lazily. `(True, False) before
  (1..Inf)` no longer dies.
- `.trans("a" => Nil)` leaves the text alone, and the last of two equal keys
  counts in the list form and with `:d`.
- `(1, 2) ~~ \(1, 2)` is False, as only a Capture matches a Capture;
  `NaN ~~ :so` asks for the truth of `NaN`; a list element without the method
  a Pair names does not match instead of dying; a `Version` can be matched
  against a range of numbers and a `Buf` against a signature.

(#25240)
