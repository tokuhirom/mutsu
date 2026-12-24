# A positional Pair is no longer lost from a slurpy

`sub n(*@p, :$a) { @p }; n("a" => 5)` gave an empty list: a Pair passed as a
positional argument was left out of `*@p`, `**@p` and `*$x` when a named
parameter had the name of its key (#23693).
