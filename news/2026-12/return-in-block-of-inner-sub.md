# `return` in a block leaves the inner sub that wrote it

In `sub outer() { sub inner() { apply({ return 1 }) }; inner() }` the `return`
left the wrong routine from the second call of `outer` on.
