# Stores into attributes that hold typed containers

- A store into an `@` or `%` attribute respects the container the attribute holds. After `@!l := my Int @i`, an assignment to `@!l` or through the accessor checks the elements against `Int`. A `Nil` stored through an `is rw` method becomes the container's default. `$o.x = @a[0, 1]` and `$o.l.Slip` keep the containers of the elements.
- `for @a <-> $e { my $e = 5 }` reports the redeclaration and writes the element, as Rakudo does.
