# Listing a `Match`'s captures and refusing a rule call are cheaper

`$/.values`, `.kv`, `.pairs`, `.antipairs` and `.list` on a `Match` now take the
same short path as `.made` or `.Str` when one call site runs them again and
again. They were left out of it because the same names hand out element
containers on arrays and hashes, which a match does not have.
`make $/.values[0].made`, a common line in grammar actions, is the case that
gains.

A grammar makes most of its rule calls at a character that no candidate begins
with. Such a call is now refused before the name and arguments of the rule are
prepared.
