# A `multi` in a `unit class` body extends the family its file imported

A module written as `use Base; unit class Kid; multi sub f(Int) is export {...}`
now exports the whole `f` family, including the candidates it imported from
`Base`, as rakudo does. Before, only the class's own candidate was exported, so
a module that re-exports both through one `sub EXPORT` lost `Base`'s
candidates. ake's `task 'name', {...}` died with "Cannot resolve caller"
because of this (#20428).

A `use` in a block keeps the imported family on the registry path when the
block declares multis of the same name (ADR-8751 stage 2). The check
(`block_multi_names`) only read the block's direct statements. A
`unit class` or `unit module` declaration wraps the rest of the file, so it
now also reads that declaration's body.
