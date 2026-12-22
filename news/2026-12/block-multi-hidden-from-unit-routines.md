# A block's `multi` candidate no longer reaches a routine written outside it

With `multi h(Int)` at the top level and `sub f { h(1) }`, a block that
declared its own `multi h(Int $ where * > 0)` and called `f()` made `f`
dispatch to the block's candidate. A routine written at the top level now
dispatches over the top level's candidates only, as rakudo resolves the
call lexically; the block's own code still sees both (#22076).
