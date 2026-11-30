# Nil reaches augmented ancestor methods

Method calls on `Nil` now resolve methods added by `augment` to its `Cool`,
`Any`, or `Mu` ancestors before applying `Nil`'s fallback behavior. This also
applies to hyper method calls. Calls to unknown methods still return `Nil`.
