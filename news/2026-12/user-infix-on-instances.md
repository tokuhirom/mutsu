# Operators on user classes no longer slow plain arithmetic down

Declaring any `infix:<op>` switched off every compiled fast path for arithmetic, in the whole process: numeric loops, small numeric methods, and the specializing tier. A program that loads `Math::Matrix`, whose `+` and `*` take matrices, paid for that in code that never touches a matrix.

A `multi` operator with a parameter of a user class cannot be reached by two plain numbers or strings, because the core candidate answers those. Such a declaration now leaves the fast paths on. An operator that plain values can reach (untyped, typed by a core type, a role or a subset, a `proto`, or one an `EXPORT` sub returns) switches them off as before.
