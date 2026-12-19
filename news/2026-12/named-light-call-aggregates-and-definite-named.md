# Faster sub calls with `@x` positionals or `:D` named parameters

A sub that takes named parameters goes through the light named-call path,
which binds parameters straight into the callee's slots. Two common shapes
missed it and took the general binder (~36k instructions per call):

- plain `@x` / `%x` positional parameters next to named ones
  (`sub length-calc-md(@a, @b, :$mid-point, ...)`). The light path now binds
  the caller's Array/Hash container itself, as the positional-only light path
  already did. Arguments it cannot take as they are (a Range, an object hash, a
  scalar) still go through the binder;
- a `:D` named parameter with a constant default (`Bool:D :$mid-point = False`).
  A supplied value is checked against the whole type, smiley included, and the
  default was already verified against it. A `:U` named parameter, or a `:D`
  one without a default, still takes the binder.

Math::NIntegrate's `length-calc-md(@a, @b, :!mid-point, working-precision => Num)`
call shape went from 7.0 µs to about 2 µs per call (rakudo 1.3 µs).
