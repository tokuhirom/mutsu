# A role-mixed type object warns in string context, naming its composed type

A role mixed into a type object (`my $t = Int but R`) is still a type object,
and rakudo stringifies it to `""` with the uninitialized-value warning, naming
the composed type: `Use of uninitialized value $t of type Int+{R} in string
context.` mutsu got this wrong in two ways (#20654):

- prefix `~` and interpolation rendered the gist, `(Int+{R})`, with no warning;
- `.Str` delegated to the wrapped type object and named `Int`, and `.Stringy`
  rendered the gist silently.

All four now resume with `""` and name `Int+{R}`; prefix `~` and interpolation
also name the variable, as they do for a plain type object. A composition or
base class that declares its own `Str` still answers. `.Str` and `.Stringy`
still omit the variable name, the half of #20654 that stays open.
