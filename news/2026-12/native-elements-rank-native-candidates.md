# Native elements and arithmetic pick the native candidate

`multi b(int)` beside `multi b(Int)` is now chosen for an element of a natively
typed array (`b(@ints[0])`) and for native arithmetic (`b($i + 1)`), as it was for
a native variable. A slice of a lazy array passed to an `@` parameter holds the
array's own containers, so a store through the parameter reaches the array, and
`@p[0].VAR` over any slice is a `Scalar` (#23866).
