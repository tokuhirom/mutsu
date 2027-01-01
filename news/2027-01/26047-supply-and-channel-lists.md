# Lists of supplies and channels stay lazy, and are false when empty

`if $supply.list { ... }` no longer takes the true side when the supply emits nothing, and the same goes for a `Channel`'s list: the first element decides. A sigilless `+slurpy` parameter takes such a list as it is, so `f($channel.list)` calls `f` right away instead of waiting for the channel to close.
