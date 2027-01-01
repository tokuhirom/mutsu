# Rebinding a module's variable leaves the variable it was bound to

`my $n = 0; my $bound := $n;` in a module, and a sub of the module that runs
`$bound := $other`: when the module came from the precompilation cache, the new
binding was written through the old container, so `$n` read `$other` as well
(#26029). `$bound` now gets the new container alone, as in the run that compiles
the module. `$bound++` in a sub also steps the container another sub bound, and
no longer the one the variable had first.
