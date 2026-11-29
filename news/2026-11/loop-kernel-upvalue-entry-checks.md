# Captured-array reads in loop kernels check their dispatch once per entry

A loop kernel reading a captured array's element (`@alias[$i +& 255]` in a
`start` block) asked, on every read, whether the core subscript answers it:
no `rw` return context, no core-subscript re-entry, no user
`postcircumfix:<[ ]>` candidate. The last of these is a function-table probe
under a lock. None of them can change while a kernel runs, since a kernel
runs no user code, declarations or `EVAL`s. They are now asked once at the
kernel's entry, as the kernel element helpers already ask theirs.
`bench-threads` drops from 154.3M to 139.3M instructions (callgrind).
