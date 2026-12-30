# Write through a name that a closure binds to a captured variable

A closure that outlived the routine which declared `$z` lost what it wrote
through another name for it:

```raku
sub mk { my $z = 1; -> { my $w := $z; $w++; $z } }
my &f = mk();
f();
say f();   # was 2, now 3
```

- The source of a `:=` in a closure counts as written, so the closure and the
  variable share one container. The same goes for `@a[0] := $z` and
  `%h<a> := $z`.
- `sub g { $y := $x }` binds the `$x` that `g` closes over, not a variable of
  that name in the block that calls it.
- A name bound to a read-only parameter in a closure refuses assignment, also
  through a second bind (`my $z := $p; { my $w := $z; $w = 3 }`).
- `is default(...)` stays with a variable that a closure captures.
- An `is rw` method with arguments refuses an assignment to an attribute that
  was bound to a value (`$!x := 5`), and `+=` runs the method once.
