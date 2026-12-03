# A lazy typed array's element type error names the array

`my Str @s = lazy gather { take 1 }; @s[0]` failed with "Type check failed
for an element of @_", where rakudo names `@s`. A typed array's lazy tail
checks each element as it reifies it (ADR-19760), but the array value had no
record of the variable it was stored into, so the error used a placeholder.

An `Array`'s lazy tail now carries the name of the `@` variable the store
put it in, as rakudo's container descriptor does, and a reified element's
type-check failure reports it (#20160).
