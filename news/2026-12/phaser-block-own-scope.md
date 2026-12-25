# A phaser's block is a scope of its own

`{ LEAVE { my $v = 'inner' }; say $v }` declared `$v` in the block around the phaser. The bodies of
`LEAVE`, `KEEP`, `UNDO`, `ENTER`, `PRE` and `POST` now have their own scope when they are written
over a block; `LEAVE $n++` still runs in the scope around it. A closure also sees a `my class` of the
block it is written in instead of an outer class of the same name (ADR-23781).
