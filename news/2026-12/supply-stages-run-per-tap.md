# The callbacks of a Supply stage run when it is tapped

`Supply.from-list(1, 2).map({ say "x"; $_ })` printed `x` twice at once, and never
again however often the result was tapped. The callbacks of `map`, `grep`,
`reduce`, `produce`, `unique`, `squish`, `sort`, `min`, `max`, `minmax`, `first`,
`classify`, `categorize` and `start` now run for each tap, one value at a time
where the stage allows it, as in rakudo. The block of a `supply { }` below such a
stage also waits for the tap. (#24166)

`first(..., :end)` without a match gives `Any`, as `tail` does.

The list of a supply inside another list now shows its objects through their own
`gist`: `say ((supply { emit A.new }).list, 2)` printed `((A<28>) 2)`.
