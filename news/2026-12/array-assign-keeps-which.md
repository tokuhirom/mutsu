# `@a = ...` and `%h = ...` keep the container's `.WHICH`

Whole-container assignment already wrote the new contents into the Array or
Hash a variable is bound to, so `:=` aliases and itemized holders saw them.
The refill, though, came from a clone of the new contents, and a clone mints a
fresh object id. So `@a.WHICH` changed on every assignment, where rakudo's
`Array.STORE` keeps it (#19758).

The in-place refill now carries the old container's id over
(`WhichId::inherit`), for arrays and hashes alike. Typed, shaped, native and
`is default` arrays keep their descriptor as before.

One shape still replaces the Array: assigning a lazy list (`@a = 1..*`) binds
a lazy-list value, because a lazy array is not an `ArrayData` yet. That is
#19760.
