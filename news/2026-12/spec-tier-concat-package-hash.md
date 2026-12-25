# Faster methods that build a key and look it up in a module's cache

A method or sub that runs often is compiled to a specialized body. Two more
operations now run inside it: joining strings with `~`, and reading a `%hash`
that belongs to the enclosing module or package (`%cache{$key}:exists`,
`%cache{$key}`). A caching sub of that shape used to leave the compiled body at
the first such operation on every call.
