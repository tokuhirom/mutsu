# Multis with a term parameter and named arguments are called faster

The candidate of a `multi` that takes a `\x` beside named parameters, as
`multi inserts(\haystack, $needle, :&cmp, :$force)` does, went through the
general binder on every call. It now binds the way the same signature does in a
plain sub, and later calls with the same argument types skip the search for
the candidate as well.
