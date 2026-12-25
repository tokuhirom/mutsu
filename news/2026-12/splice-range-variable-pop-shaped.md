# `splice` takes a Range from its variable, and `&pop` refuses a shaped array

`@a.splice(5, 1, |($range,))` puts the elements of the range into the array; it used to insert the range itself. `pop` and `shift` called through `&pop` or `&::('shift')` now refuse a shaped array with `X::IllegalOnFixedDimensionArray`, as the direct calls do; they used to remove a row.
