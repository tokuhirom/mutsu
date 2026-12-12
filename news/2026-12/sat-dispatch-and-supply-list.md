Multi dispatch now checks that an empty named slurpy subsignature,
`*% ()`, receives no surplus named arguments before selecting the
candidate. A class's own methods precede candidates flattened from
roles within the same dispatch tier.

`Supply.List` now returns the emitted values, like `Supply.list`.
Together these fixes make the REA SAT dispatch tests work under mutsu.
