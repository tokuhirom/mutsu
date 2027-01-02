# `$x ~~ CArray[num64]` is remembered when it does not match, too

Matching against a class with a role mixed in took the type apart on every
`False` answer. The answer is now kept per class and type object, as the `True`
answer for a type's own instances already was.
