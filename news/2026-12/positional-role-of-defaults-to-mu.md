# A class that does a bare Positional or Associative reports Mu from `.of`

A class that composes `Positional` or `Associative` without a type parameter
gets `.of` from the role, whose value parameter defaults to `Mu`. mutsu
returned no answer for such a class, so NativeCall's `validnctype`, which asks
`.of` of a `CPointer` class that does `Positional` (LibGit2's `Git::Config`),
failed and the module did not load (#21783).

`.of` now answers `Mu` when the class does `Positional` or `Associative` and
the composition names no type.
