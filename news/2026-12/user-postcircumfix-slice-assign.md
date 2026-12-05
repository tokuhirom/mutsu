# A slice assignment through a user `postcircumfix:<[ ]>` stores each value

Array::Rounded rounds its indices through its own `postcircumfix:<[ ]>`
candidates, which delegate to the CORE routine. With them,
`@a[0.5, 1.5] = <S Z>` stored the whole list `(S Z)` in one element. The
regression came when #20215 began importing a module's proto of a built-in
operator at parse time, which made the store probe the user candidates.

The probe runs the candidate only to learn which index it hands the CORE
routine. For a slice, the CORE routine runs again for each element, so the
probe recorded the last element instead of the slice. It now keeps the first
index the candidate delegated with, and passes a captured `Seq` as a list.

The CORE assignment form, `postcircumfix:<[ ]>(@a, (0, 1), <X Y>)` (and
`<{ }>`), now assigns a slice element by element instead of treating the
list as one key (#20310).
