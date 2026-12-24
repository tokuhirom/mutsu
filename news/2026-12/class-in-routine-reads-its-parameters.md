# A class in a routine reads the routine's parameters after it has returned

- `sub f($a) { class { has $.n = $a } }` gives `f(3).new.n` as 3. The
  initializer used to see the parameter only while `f` was still running, and
  `Any` afterwards.
- Methods and attribute initializers of such a class read the routine's `@_`.
  They used to be refused (#23158).
- A method that reads `@_` or a `$^a` with no such variable around it is
  refused when the program is compiled, as in Rakudo, not when it is called.
