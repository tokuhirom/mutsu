# `return` in a block leaves the activation that created the block

When a sub called itself and handed on a block with a `return`, the innermost
running activation of the sub took that `return`. Now the activation that
created the block does, as with Rakudo, also for a block that `.map`, `.first`
or a regex runs, and for `fail`. Methods were right before (#25569).
