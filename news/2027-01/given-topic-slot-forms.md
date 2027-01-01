# `given` and `with` are faster in three more forms

A match against a type inside the block (`with $x { if $_ ~~ Str { ... } }`), a
`when` ladder with no `default`, and a block with a parameter
(`given $x -> $v { ... }`) no longer look `$_` up by name. An exception that
leaves two nested `given` blocks also restores `$_` in programs that read names
at run time.

A `when` in a `given` block that ends a routine and starts with a `my` declaration
now matches the topic, and a lazy `gather` can suspend inside such a block.
