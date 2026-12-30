# `.hyper` and `.flatmap` of a lazy array

- `my @b = lazy 1..4; @b.hyper.elems` failed with "Cannot .elems a lazy list", and so did `.sum`, `.sort`, `.reverse`, `.tail` and others after `.hyper` or `.race`. A hyper or race sequence over a source that ends is no longer lazy.
- `.flatmap` over a lazy array passes the elements themselves to its callback: `@a.flatmap({ $_++ })` changes the array, and a list held by an element stays one item (`$(1, 2)`).
