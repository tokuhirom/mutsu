# Slices, native values and Pairs keep their nature as arguments

A slice passed to a routine that writes its elements hands over the elements
themselves, so `sub f(@p) { .[1] = 9 for @p }; f(@a[1 .. *])` changes the
array instead of dying with "Cannot modify an immutable …". `f(my int $x = 5)`
picks the `int` candidate of a `multi`, and a `Pair` that `?? !!` picks is a
positional argument. A flip-flop or a `state` variable in an `elsif`
condition keeps its state from one pass to the next, a `BEGIN` between two
`multi` candidates sees the earlier one, and `.head` and `.tail` see what
another thread has just pushed. These restore twelve distributions, among them
PDF, Cairo, JSON::Stream and Bitcoin.
