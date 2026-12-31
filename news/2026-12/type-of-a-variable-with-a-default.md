# A routine checks the type of an outer variable with a default

`my Int $k is default(4); sub f { $k = "x" }` stored the string. The store
dies with a type error now, and `Int()` converts, as they do without the
default.

An operator or a `where` that itself writes the variable being updated runs
once; its write is replaced by the result, as in Rakudo.
