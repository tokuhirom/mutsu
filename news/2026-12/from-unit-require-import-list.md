# `require` with an import list reads a from-unit unit's export package

A user `CompUnit::Repository` can answer `need` with a `CompUnit` over
`CompUnit::Handle.from-unit($stash)`. A `require M <&f $x>` of such a unit now
imports the listed symbols from the unit's `export-package<DEFAULT>`, as
rakudo does, instead of looking them up in the merged package (where `M::f`
may be a different routine) and reporting them missing (#21291).
