# `sort` on plain numbers and strings compares less

Sorting a list of nothing but `Int`s, or of nothing but `Str`s, checks the kind
of its elements once instead of at every comparison. The same holds for
`sort(*.chars)` and other key functions whose keys are all `Int`s.
