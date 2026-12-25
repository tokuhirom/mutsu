# `@l.map({ $_[0] => $_ })` spends less on each element

A Pair built from a variable holds the variable's container, so each element of
`%h = @l.map({ $_[0] => $_ })` puts its topic in a container. mutsu found that container
through the general by-name route and later copied the value several times while filling
the hash. The topic of a block is now put in its container directly, and the hash fill
reads each value once (#23857).
