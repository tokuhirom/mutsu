# A class with a typed `our` compiles under `mutsu -c`

`mutsu -c` and `mutsu --doc` install the package symbol of every `our` variable
when they compile a unit, as a run does. `class C { our Int $t }; BEGIN C` no
longer stops there with "Type check failed in assignment to $t; expected Int
but got Any" (#23893).
