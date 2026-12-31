# A nested module reads the variables of the modules around it

- `module M { my $z = 4; module N { our sub f { $z } } }` read, and wrote, a `$z`
  of the calling code when there was one, and found nothing otherwise. The same
  held for constants and for a class or role inside the module. They now use the
  nearest package that declares the name.
- `$z.push: 3`, `$z[0] = 7` and `$z<k>:delete` in a routine of a module changed
  the caller's `$z` when the module's own `$z` holds an array or a hash.
- A `my` in a block that stands in a class body no longer replaces the class's
  variable of the same name.
- `my Str @s = @a, 1` crashed when another thread changed `@a` meanwhile.
