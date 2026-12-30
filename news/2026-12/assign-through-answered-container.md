# Assignments through the container a call answers

- `f(0) = f(0)`, with an `is rw` routine that answers the same container on both
  sides, no longer ends in "Too deep recursion" or a hang. The value the right
  side holds is stored; before, it was the container itself, so
  `raw($s) = raw(@a[1])` also left `$s` tied to the element.
- `f() = |@b` stores a Slip, not the first element of `@b`.
- A closure called where it is written shares the variables it hands to another
  call: `(-> { inc($r) })()` changes `$r`.
- `@a[0;0]` of an element that is one value is a container: `inc(@a[0;0])`,
  `my $z := @a[0;0]`, `given @a[0;0] { $_ = 7 }` write `@a[0]`.
- `%h.push: (a => @b.Slip)` stacks the elements of the Slip.
