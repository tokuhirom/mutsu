# An imported enum key or a constant selects a role candidate

`use Types; role Amount[ASSET] { ... }` failed with "Invalid type 'ASSET' used
in role parameter list" when the enum key came from another module: the running
`use` binds an imported key as a term of the importing block, which the role's
parameter check did not consult. A role's bare value parameter (an enum key, an
imported one, or a `constant`) is now resolved where the role is declared, as
rakudo does at compile time, and stored as a literal-value parameter, so the
scope that instantiates the role need not see the name. This unblocks
TXN::Parser, TXN and TXN::Remarshal (#20626).
