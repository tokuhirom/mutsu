# A block's `my subset UInt` stays in its block

A `my subset` that took the name of a core type also answered for that name in
code written outside its block, once that code ran inside it: a method, a
`multi` or an attribute declared `UInt` checked the block's subset. A type
name now means what it means where it is written, and a subset of the program
hidden by a block's one is read the same way.
