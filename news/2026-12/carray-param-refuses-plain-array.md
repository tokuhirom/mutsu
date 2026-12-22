# A plain Array passed to a `CArray[T]` parameter is refused

A native routine with a `CArray[Str]` parameter accepted a plain Raku Array.
mutsu built a `char**` for the call and freed it when the call returned, so a C
library that kept the pointer read freed memory afterwards. A numeric
`CArray[T]` parameter took the same shape through a copy-in/copy-back buffer.

Rakudo refuses such a call: `Native call expected argument 1 with CArray
representation, but got a P6opaque (Array)`. mutsu now refuses it with the same
message. A `CArray[T].new(...)` argument is unchanged: C is handed the array's
own storage, so a pointer it keeps stays valid (#9938).
