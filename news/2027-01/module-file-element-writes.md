# Module routines that store into a file's array or hash are faster

`%h{$k} = 1`, `@a[$i]++`, `%h{$k} += 2` and the like in a routine, where `%h` or
`@a` is a `my` of the file, went through the general element store, which put the
variable in the routine's environment for the time of the store. They now find
its container once and store into it, as a routine's own array or hash does.
