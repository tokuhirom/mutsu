# A class's regex taken as `&r` belongs to the class

`&r` of a `my regex r` declared in a class outside any module answered `GLOBAL`
as its `.package`, and matching with it could not reach the lexical rules
beside it: `"Dx" ~~ &g` died with "No such method 'c'". It now answers the
class (or role) and matches wherever the code object is passed.
`&?ROUTINE.name` inside such a regex is `g` instead of `&g`, `<{ $r }>` accepts
one, and `^add_method` installs one (#24241).
