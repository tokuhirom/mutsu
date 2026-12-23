# `state` starts over in the last block of a closure

A bare block is a new block on every run of the block around it, so its `state` variables start from their initializer again. That already held for a block in the middle of a body and at the end of a named routine; now it also holds for the last statement of a closure, a method, a `when` or a `given`. In the same place, `{ { my @a = 1 }; { state @a = 5, 6; say @a } }` no longer starts the `state` variable with the value of the sibling block's `my`.
