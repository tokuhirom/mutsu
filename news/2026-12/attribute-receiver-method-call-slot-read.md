# `$!attr.method` reads the attribute through the slot cache

A method call whose receiver is a scalar attribute (`$!right.rank`) first
checks whether the attribute holds a Hash or Array, which a container method
mutates in place (#20948). That check read the attribute by name: it parsed
the twigil, interned the name and probed the instance's attribute map, about
1,600 instructions per call. When the call site's target local is that same
attribute, the read now goes through the chunk's slot table and its per-site
cache, as a plain `$!right` read already does.

Measured with callgrind (#21074): constructing LeftistHeap's `HeapNode`, whose
`TWEAK` makes five such calls, went from 75.6k to 71.4k instructions.
