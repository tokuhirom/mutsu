# `will begin` and a bare `BEGIN my $x` run at parse time

Two more BEGIN-time shapes now run when the parser reaches them, as on rakudo
(ADR-20414):

- **`will begin`.** A `will begin { ... }` on a plain top-level variable runs
  with `$_` bound to the variable's unit-pad container. What it leaves in that
  container, and in any other unit variable it reaches, is what the
  declaration adopts. A `will begin` that dies fails the compile at the
  declaration, before anything after it is parsed. Before this, every
  `will begin` was a BEGIN-time prologue effect, which held every later
  `BEGIN` and `use` of the unit in the prologue.
- **A bare `BEGIN my $x` with no initializer.** It declares `$x` at parse
  time, holding its default, as `BEGIN my @a` and `BEGIN my %h` already did.

```raku
my $w will begin { $_ = 3 };   # at parse time
say $w;                        # 3
BEGIN my $s;
BEGIN $s = 4;
say $s;                        # 4
```

A `given` body's `$_` is its own topic, so the closedness scan no longer
counts a write to it as a write to the unit's `$_`.
