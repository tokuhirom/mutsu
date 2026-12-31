# A `&name` parameter hides an imported routine inside nested blocks

With `use Test`, `sub f(&ok) { (1,).map({ ok(1) }) }` called the `ok` of `Test`
when that was the first call of the name in the program. So did `gather`,
`EVAL` and the methods of a class in the routine. The registration of an
imported routine, which runs at its first use, no longer replaces the `&name` of
the scope that is running.
