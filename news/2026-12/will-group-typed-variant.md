# A `will` declaration lowers to a typed `Stmt::WillGroup`

`my $x will begin { ... }` used to lower to a plain `Stmt::SyntheticBlock` holding the
declaration and its trait phasers. The BEGIN-time prologue and the exit-phaser lift each worked
out that a block was a `will` group from its shape: a `VarDecl` followed by phasers, one of them a
`begin` (or an exit phaser). Any other desugaring of the same shape would have been taken for one.

The lowering now builds `Stmt::WillGroup`, through `ast::var_will::group`, and the six consumers
match that variant and read it through `ast::var_will`'s readers (ADR-21128 slice 2). Code that
only flattens or walks a statement sequence matches the new `ast::sequence!` pattern, which covers
both the plain block and the typed group, so the next desugaring to get its own variant changes
the macro instead of each of those sites. The `synthetic-block-consumers` frontend-debt ceiling
falls accordingly. Behaviour is unchanged.
