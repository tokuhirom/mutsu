# A role header takes a parameterized `is` parent

`role R is Hash[K, V] { ... }` was a parse error. The role-header `is` clause
read a parent's name but not its `[...]` type arguments, so the bracket was
left behind: "Two terms in a row" for a parameterized role, and "Missing block"
otherwise. A class header and a role's `does` clause already accepted the
form. The role header now reads the arguments the same way, so the parent
takes part in composition and punning. Net::Telnet's
`my role TypedStorage[::TValue] is Hash[Request, TelnetOption]` now parses.
That distribution still needs #20607 (`name:sym(EXPR)`) and #20608 (a role's
parent through `.^mixin`).
