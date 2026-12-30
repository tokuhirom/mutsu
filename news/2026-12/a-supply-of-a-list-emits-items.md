# `.Supply` of a list emits items, `Supply.from-list` of a `Seq` does not

`((1, 2), 3).Supply` emits the elements of an array, so `(1, 2)` arrives as one item and a hole as `Any`. `Supply.from-list($seq)` emits what the `Seq` holds: `for $_ { }` in a `whenever` runs over the inner list. mutsu had the two the wrong way round, and `Supply.from-list` of a lazy list emitted the list itself.
