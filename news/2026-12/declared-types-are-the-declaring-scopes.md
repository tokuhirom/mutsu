# A declared type is the declaring scope's in every store

A variable, a typed array or a typed hash checked a stored value against the name of its declared type as the *storing* scope read it. A block with a `my class C` of its own could therefore put its `C` into an outer `my C $x`, `my C @a`, `my C %h` or `my %k{C}`. Every store now checks against the class the declaration named, as parameters, return types and attributes already did (#23149).

`$!` also survives a block that holds a `CATCH` or `CONTROL` phaser: only a `try` resets it, and only a `try` marks a `Failure` the block returns as handled (#23153).

`Hash.ASSIGN-KEY` and `Hash.BIND-KEY` now check the hash's value type, and `Array[C]` of two classes both named `C` are two different types.
