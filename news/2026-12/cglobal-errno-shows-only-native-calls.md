# `cglobal` errno shows only the program's native calls

Reading `errno` through `cglobal('libc.so.6', 'errno', int32)` returned
whatever mutsu's own I/O had last left in the C `errno`: a precomp cache
`mkdir` that found its directory made a fresh program see `EEXIST` (17)
instead of 0, so IConv's `t/02-conversion.t` failed its "errno is 0" check
after a successful conversion.

The runtime now keeps the program's errno in a thread-local value. It is
loaded into the C `errno` right before each native call and before a `cglobal`
read, and saved from it right after each native call returns, so the program
sees 0 at startup and the code each failing native call set, as under rakudo.
