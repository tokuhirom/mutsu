# A block's `use` binds variables exported under computed stash keys

A `use` inside a block now binds the variables a module exports under export stash keys it computes (`EXPORT::DEFAULT::{'$' ~ $n} := ...` in a loop) in that block, as rakudo does. Before, the block saw none of them and reported the variable as undeclared, because only the module's `is export` traits were known when the block was compiled; the module loaded for the `use` now says what it exports.
