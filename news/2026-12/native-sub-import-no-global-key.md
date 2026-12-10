# Importing a trait-modified sub no longer adds a `&GLOBAL::name` key

An exported sub whose value a trait replaced (`is native`, a role mixed in by a
custom `is` trait) is imported from its stored value. The import bound both
`&name` and a package-qualified `&GLOBAL::name` alias as imports. `MY::` then
listed the second one too: `use M :subs; MY::.keys` gave
`(&GLOBAL::tb-abs &tb-abs)`, where raku gives `(&tb-abs)`. The import now binds
only `&name`, as for any other exported sub (#20874). Calls through the import
resolve as before, inside a package or a class body as well.

Termbox's `t/imports.t` "Importing :subs imports correct names" check now
matches raku.
