# Attributes own their element containers; `($a, $b)` in a multi

- An attribute filled from a slurpy hash (`sub mk(*%h) { P.new(h => %h) }`) is
  writable: `$p.h<a> = 3` died with "Cannot assign to an immutable value".
- A `%` attribute, `%h is copy` and `@a is copy` no longer share an element
  with a variable bound to the source's (`my $r := %s<a>`); writing the copy
  changed the source.
- `multi f(($a, $b))` beside `multi f($x)` is chosen for `f([1, 2])` as in
  rakudo; the call was reported as ambiguous (#23279).
