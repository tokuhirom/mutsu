# A block's `my subset UInt` stays in its block

A `my subset` declared in a block under a core type's name also answered for
the core type outside the block, and calls and assignments there died (#24157).
The core type is now what the name means again after the block, and in routines
written outside it.
