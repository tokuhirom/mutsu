# A reference to an operator that does not exist is refused

`&infix:<nosuch>` gave `Nil`, or a routine that failed when it was called. It is now an `Undeclared routine` at compile time, like `&nosuch`. In a `constant`, a `BEGIN` or the argument of `is equiv(...)`, `is tighter(...)` and `is looser(...)`, the error is `Could not find a compile-time-value for lexical &infix:<nosuch>`, as in Rakudo. Metaoperators of an existing operator, such as `&infix:<R->` or `&prefix:<[+]>`, stay available.
