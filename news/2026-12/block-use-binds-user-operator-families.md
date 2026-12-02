# A block-scoped `use` binds user operator families lexically

`{ use M; ... }` where `M` exports a multi family of a user operator that is not a built-in one
(`multi infix:<+/+>`, `multi prefix:<¬>`) used to alias the candidates into the routine registry
for the duration of the block. A sub written outside the block, called from inside it, therefore
still saw the operator. In rakudo it does not.

Such a family now binds in the block's lexical import set as its dispatcher value, as plain multis
and plain `sub` operators already did (ADR-8751 stage 2). Its infix, reduction, hyper, prefix and
`&infix:<…>` uses read the set. A closure created in the block keeps the family after the block
exits, and the import no longer writes the registry. A block that declares its own `multi` of the
operator keeps the registry path, so the block's candidates and the imported ones still dispatch
together.
