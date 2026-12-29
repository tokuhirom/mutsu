# A wider multi method no longer runs an unused conversion

When an exact match wins, checking the source and target types of a wider
coercion no longer calls its constructor. This removes six warnings from
SQL::Abstract when passing the List type object. A trial bind that checks
a `where` clause still sees the converted argument (#25377).
