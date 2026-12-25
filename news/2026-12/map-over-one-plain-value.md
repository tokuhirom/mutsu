# `$x.map({ $_++ })` over one plain value dies instead of losing the write

- `.map`, `.grep`, `.first` and `.flatmap` on a variable or an element that
  holds one plain value (`my $x = 1; $x.map({ $_++ })`) make `$_` read-only, as
  Rakudo does. `for $x { $_++ }` still writes to `$x`.
- `$x.grep(…)` over one value runs its matcher when the Seq is read.
