# Absent named `%`/`@` sub-signature parameters bind empty; substitutions stringify objects through `.Str`

- A `for` loop's pointy block with `$ (:%prefixes)` now binds an empty Hash
  (or an empty Array for `:@a`) when the unpacked value has no such key.
  It used to die with "Odd number of elements found where hash initializer
  expected".
- The replacement of `S///` / `s///` / `.subst` is stringified through the
  object's own `.Str` method instead of its default `Name<id>` form.

Together these make Sprockets' tests pass (#22560).
