# `.can` of a callable has no name list of its own

The callable dispatch's two `.can` arms, each a hard-coded list of method
names, are deleted: `Mu.can`'s method-table row already answers `.can` for a
`Sub`, a multi's `Routine` and a `Block` (ADR-11276 §9.230).
