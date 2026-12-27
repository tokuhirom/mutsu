# A variable is not declared by a type, constant or enum key of its name

`class Local { }; say $Local` printed `(Local)`, and `constant c = 3; say $c` printed `(Any)`.
Both are now refused when the program is compiled: "Variable '$Local' is not declared".
