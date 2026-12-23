# A store to a key of a value that is not Associative

- `%h<a><b><c> = 1` over a number, and `<k> =` on an Array in an array, an enum value, a Sub or an Exception fail with `Type Int does not support associative indexing.`; the store replaced the value or was dropped.
- `$x[0] = 1` assigns a variable that holds a Hash, a SetHash or an enum value, and a store to a capture of a Match is refused.
