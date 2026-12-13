# An anonymous type is in no stash

`my $c = class { }` (and `role { }`, `grammar { }`, `anon class Foo { }`)
listed its internal registry name in `GLOBAL::` and in the enclosing
package's stash, as `__ANON_CLASS_0__` or a `Foo` with a stray suffix key.
Rakudo installs an anonymous package nowhere, and mutsu now lists none
(#21636). The type itself works and displays as before.
