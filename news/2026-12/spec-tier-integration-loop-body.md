# Compiled method bodies run a numerical-integration rule's step

The method specializing tier (ADR-22739) now compiles the loop body of a
numerical-integration rule's step, as Math::NIntegrate writes it:

- typed `my` declarations (`my Bool:D $w = ...`), whose value the body checks
  itself; a frame that continues the body registers the constraint first;
- `$x ~~ Numeric:D` with a built-in type on the right, and `$x ~~ Inf | -Inf`
  with numeric constants on the right, each remembered per value kind;
- `my @point = ...` in a loop, `@!a.push($v)`, `@!a = []` and `@!a.elems` on
  the receiver's array attributes, in place;
- `.abs` and `.isNaN` of a number, and `$x += ...` on a `my`;
- an op the tier does not compile inside a branch: the frame runs that
  branch when it is taken.

The trapezoid fixture (`benchmarks/spec-tier/trapezoid.raku`) now runs
`Rule.integrate` without a frame.
