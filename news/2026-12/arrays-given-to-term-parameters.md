# An Array given to `\h` is no item, whatever else the signature holds

`sub f(\h, *%) { (h, 1).flat.elems }; f(@a)` counted the whole `@a` as one value. A `\h` beside `*%`, `$?`, or with a `where` was made an item when it went into a list or a capture. It is the caller's Array or Hash itself now, as with a plain `sub f(\h)`.

A sub that bound the caller's variable to another array (`sub f(\h, *%) { @a := @b }; f(@a)`) overwrote `@b` with the old contents of `@a` when it returned. Nothing is written back now.
