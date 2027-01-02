# Multi-dimensional stores take the lock for every kind of number as a key

`$obj.h{1.5;2} = v` beside another thread stored without the container's lock when a neighbouring
element was no hash, since only strings and whole numbers counted as one key. Every number, an enum
value and the keys of a hash with typed keys (`has %.h{Int}`) do now, and an object without
subscript methods of its own no longer turns the lock off (#25590).
