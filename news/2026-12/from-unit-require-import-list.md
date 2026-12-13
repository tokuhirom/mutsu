# `use` and `require` with an import list read a from-unit unit's export package

A user `CompUnit::Repository` can answer `need` with a `CompUnit` over
`CompUnit::Handle.from-unit($stash)`. Importing from such a unit now works the
way rakudo does it, from the unit's export package (its `EXPORT`). A plain
`use M` imports the `DEFAULT` exports, `use M :tag` imports that tag's, and
`MANDATORY` comes either way. `require M <&f $x>` reads the listed symbols from
`DEFAULT`. Before this, both looked in the merged package, where `M::f` may be
a different routine, and reported the symbols missing (#21291).
