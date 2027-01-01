# A block's sub over an outer `multi`, and a sub named in a loop's expression

With `multi q` candidates in the file and a plain `sub q` in a block, a sub
beside the block called the block's `q`. And a routine declared inside an
expression of a `for`, `while` or `loop` body (`my &k = sub q { }`) stayed in
place of an outer `q` after the loop.
