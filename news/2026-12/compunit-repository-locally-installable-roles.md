# `CompUnit::Repository::Locally` and `::Installable` are roles

A repository class can now do `CompUnit::Repository::Locally` and
`CompUnit::Repository::Installable`, as rakudo's own repositories do. Before,
mutsu knew the two names only as type names, so
`also does CompUnit::Repository::Installable` died with "Unknown role"
(CompUnit::Repository::Lib, #21780).

Both roles are Raku source preludes, the same way the `CompUnit::Repository`
role body is provided (ADR-20604). A program or module gets them only when it
composes them. Locally follows rakudo's role: `$.prefix`, the public
`$.abspath`, `$.WHICH` and `$.path-spec` that `new(:prefix)` settles, one
instance per class and path, `Str`, `gist`, `raku`, `source-file`, and an `id`
that is the SHA-1 of the path-spec. Installable does `CompUnit::Repository`
and requires `install` and `can-install`. The decision is recorded as ADR-21780.
