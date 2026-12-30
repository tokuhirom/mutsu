# `-> [$a, *@rest]` in `for`, `given` and `if`

- `*@rest` called a `sub flat` that the program declares. It uses the method.
- `*@rest is raw` holds the containers of the elements, so `@rest[0]++` writes
  the unpacked array, as it does in a routine's signature.
- `my @r := @a[1, 2].flat.list` binds the elements' containers.
