# A block shares the topic its creator keeps in a local slot

A closure that assigns to `$_` writes to the topic of the code that made it, also
when that code holds its topic only in a local slot. The assignment used to go to
a copy.
