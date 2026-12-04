# `mzef` reaches the ecosystem again: `.tree` with closures descends into every list

`mzef install` and `mzef info` of a remote distribution failed on `main`
(#20179). `Zef::Client` builds its repository list with
`.tree({$_}, *.map({ ... }))`, but zef's `plugin-lookup` had already walked
that nested configuration through a routine parameter, which left its
elements held as container cells. `.tree` with closures only descended into
an element that was a bare list, so the per-group `map` closure never ran
and the repositories were never instantiated.

`.tree(&first, *@rest)` now follows rakudo's
`first(@rest ?? self.map({ .tree(|@rest) }) !! self)`: an element read
through its container still descends, an inner closure receives the mapped
`Seq`, and the last closure receives the element list itself rather than
an itemized copy or an already-mapped one. No CI job installs from the
remote ecosystem, which is why the regression was not caught there.
