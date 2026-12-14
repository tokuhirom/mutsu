# `.VAR` reflects each activation of a variable on its own

A plain variable's `.VAR` was cached under the variable's name, and the cache
outlived the variable. The next loop iteration, the next call, or another sub
with a same-named `my $x` got the same reflection, so `.VAR.WHICH` was equal
for different containers. A variable whose `.VAR` is taken is now boxed into
its own cell at each declaration, so every activation reflects its own
container. Only declarations that are reflected pay the extra allocation.
Fixes #22127.
