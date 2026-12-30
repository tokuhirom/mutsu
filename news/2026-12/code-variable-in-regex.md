# A code variable in a regex is interpolated

`my &b = /x/; "ax" ~~ /a &b/` matches now, as with Rakudo. A `&` with a name
right behind it reads the variable, the way `$(&b)` does; before, it was
taken for the conjunction operator and `b` for literal text. `&b-c`, `&*b`
and `&.b` work too. `a & b` is still a conjunction, and a `&` that opens a
branch (`/a |&b/`) is still dropped. A name that nothing declares is refused
at compile time, and a sub is matched as its name, with Rakudo's warning
(#25263).
