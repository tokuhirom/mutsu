# An accessor sees an attribute the method has just written

`method set($v) { $!x = $v; self.x }` answered the value from **before** the
assignment once the method had been called often enough to run compiled (about
200 calls). No error was raised. The same happened for `$.x`, for `$o.x` where
`$o` is the invocant, inside a string (`"{self.x}"`), and for objects read in a
`.map` block of the same method. `$!x` itself was always right.

A compiled method body holds its attribute stores back until its first effect.
A read of `$!x` looked at them; an accessor call read the object, which did not
have the value yet. Accessors now look there too, and blocks and small callees
that would read an object while stores are held back are left to the ordinary
path.

mutsu 2.0.0 and 2.1.0 have the bug. `MUTSU_SPEC_TIER=off` avoids it there.
