# One module name in two repositories gives two compunits

`CompUnit::Repository::FileSystem.need` for a module name that is loaded
already, from another file, used to answer the first file's symbols. The second
file now is a unit of its own: its packages, routines, variables, exports and
`sub EXPORT` are what its `CompUnit::Handle` answers, and `merge-symbols` can
put it into `GLOBAL` when only a `need` loaded the first.

Also fixed on the way: `export-package` of a file without a package was empty
when a repository's `need` loaded it, and `Foo.WHO` answered another package's
routines after `GLOBAL::<Foo>` was bound to that package (#24534).
