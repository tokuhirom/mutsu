# `.grep({...}).map({...})` over blocks without an effect runs as two plain loops

A chain of `.map` and `.grep` runs its blocks in turns, one element at a time,
because a block may see what another one did. When none of them has an effect,
which now includes lookups and `:exists` tests on a hash and `.defined`, each
block runs over the whole list at once.
