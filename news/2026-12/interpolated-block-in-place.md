# `"{ $x + 1 }"` no longer opens a scope

The block of a string ran in a scope of its own, which costs more than most
expressions written there. A block that is one plain expression (variables,
elements, literals, operators, method and routine calls) has nothing to keep in
that scope, so it is now compiled in place, as `"a" ~ ($x + 1)` is. A block with
a declaration, an assignment, a match, a closure or several statements is run
as before.
