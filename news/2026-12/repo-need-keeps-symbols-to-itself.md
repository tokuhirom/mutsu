# `$*REPO.need` no longer publishes what it loads

`$*REPO.need($spec)` made the loaded unit's classes and modules visible by name
at once. As on Rakudo, they now stay in `$compunit.handle.globalish-package`
until something merges them: `GLOBAL.WHO.merge-symbols(...)`, a `use` or a
`require`. After a `merge-symbols`, `GLOBAL::.keys` lists the merged symbols.

The stashes themselves are more complete: a module's `our` subsets are listed in
`Module.WHO.keys`, `globalish-package` lists a unit's modules and subsets and
gives access to their routines, and `export-package` lists the exports of a file
without a `unit` declarator. `GLOBAL` no longer lists an `EXPORT` package or the
program's `my subset`s.
