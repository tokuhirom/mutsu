# A type declaration with a header lowers to a typed `Stmt::PackageHeaderGroup`

ADR-21128 slice 10. `class C:ver<1.0> is export { }` used to lower to a plain `SyntheticBlock`:
the meta setters, the declaration, then the export registration. The BEGIN prologue, the stub
reorder and the package-body split each recognized it by a type declaration inside a sequence.

It now lowers to `Stmt::PackageHeaderGroup`, built only by `ast::package_header::wrap`. The
readers ask `ast::package_header` for the declaration. The `synthetic-block-consumers` ratchet
drops from 27 to 24.
