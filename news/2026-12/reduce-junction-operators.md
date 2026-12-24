# `[|] 1, 2, 3` is one junction of three values

Reducing three or more values with `[|]`, `[&]` or `[^]` built junctions of
junctions, and `[^]` could even answer the wrong truth value. The reduction now
gives `any(1, 2, 3)`, `all(1, 2, 3)` and `one(1, 2, 3)`.
