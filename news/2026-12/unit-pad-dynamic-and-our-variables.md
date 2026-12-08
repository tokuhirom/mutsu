# The unit pad holds the program's dynamic and `our` variables

Under ADR-20414 B1, a program's top-level `my $*d` (also `@*d` and `%*d`) and
its `GLOBAL` `our $x` / `our @a` are now unit-pad containers while the program
parses, as its plain `my` variables already were (ADR-20166).

- A `my $*d` declaration is no longer an effect that holds every later `BEGIN`
  and `use` in the BEGIN-time prologue.
- A `BEGIN` after either kind of declaration runs when the parser reaches it.
  It sees the variable in its static state, and the unit's declaration adopts
  the container.
- An `our` scalar's container is also its stash entry. `$GLOBAL::x` and
  `GLOBAL::<$x>` in the `BEGIN` reach the same container, and it stays
  published for the unit and its routines.

```raku
my $*d = 5;
BEGIN say $*d.raku;   # Any, at parse time
our $o;
BEGIN $o = 9;
say $GLOBAL::o;       # 9
```

`roast/S10-packages/precompilation.t` no longer keeps a top-level `BEGIN` in
the prologue.

`our %h` stays out of the pad for now. A hash element store made by a unit
routine that a parse-time `BEGIN` calls loses its write (#20485).
