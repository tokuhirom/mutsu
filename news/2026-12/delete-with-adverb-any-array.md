# `:delete` with a second adverb removes from any array

`$a[1]:delete:p`, `%h<x>[1]:delete:v`, `@!a[1]:delete:kv` and `.[1]:delete:k`
answered the right elements but left them in the array: only a subscript on an
`@` variable deleted. On a List the call now dies with "Can not remove elements
from a List".
