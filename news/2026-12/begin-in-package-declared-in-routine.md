# A `BEGIN` in a package declared in a routine writes the unit's variable

A `BEGIN` in a `package` or `module` body declared in a routine lost its write
to a variable of the unit: `my $n; sub f { module A { BEGIN $n = 4 } }; say
$n` said `(Any)`. The parse ran the `BEGIN` and left its replay in the
package body, but the BEGIN prologue's lifting walked a class declared in
code and skipped a package, so the replay only ran if the routine ever ran.
A package declared in code is now walked like a class declared in code: its
body's phasers are lifted, the replay among them. Its `INIT` and `CHECK`
phasers move to the unit's level the same way.

Closes #21019.
