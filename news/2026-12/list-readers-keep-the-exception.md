# An exception inside a deferred list is no longer swallowed

`[gather { take 1; die "x" }]`, and `X`, `Z`, `[+]` or `[max]` over a list
whose source dies while it is read, answered an empty or shortened list. The
exception now reaches the code that reads the list.
