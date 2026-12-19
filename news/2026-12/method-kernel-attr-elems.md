## `@!a.elems` and `%!h.elems` in a method body no longer need a frame

A method whose body counts one of its object's `@` or `%` attributes
(`method size { @!items.elems }`, `$!n + %!seen.elems`) now runs as a method
kernel: the count is read straight from the attribute, with no call frame.
A lazy or shaped array, a role mixed into the attribute, and a user override
or wrap of `elems` still take the ordinary path.

`method d4 { %!children.elems }` called in a loop: 17.1k -> 2.3k
instructions per call. Trie-creation fixture (N=2000): -0.56%.
