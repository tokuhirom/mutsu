# Nearest meaning of a name that is a constant and an enum key

- A block in a regex (`/a { make KV }/`) in a package with an enum reads the
  enum's key, not the constant of the same name that the file declares around
  the package.
- What a `use` in the body of one package imports no longer hides the program's
  enum key in an `EVAL` of another package of the file.
- An attribute's default that calls `EVAL` reads the constant of the scope the
  class stands in, not one of the same name where `.new` runs.
- `.new` of a class with defaults that read a constant holding no literal
  (`constant KV = [4]; class M { has $.a = KV }`) opens no scope for them when
  the constant is in scope at the call.
