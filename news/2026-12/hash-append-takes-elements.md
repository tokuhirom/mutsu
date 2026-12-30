# `%h.append` adds the elements of a Range, a Seq or a hash

`%h.append: (a => 1..3)` added the Range as one element to the values that key
`a` already had. It adds the three numbers now. The Array has containers of its
own: writing one no longer changes a variable of the appended List. A Slip that
`%h.push` stored first is flattened when more values follow.
