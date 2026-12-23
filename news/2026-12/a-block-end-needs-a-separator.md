# Text after a statement's closing brace is a syntax error

`if 1 { } say 2` and other statements that end in `}` with more code on the
same line are now refused with "Strange text after block (missing semicolon or
comma?)", as rakudo does. mutsu used to run the two as separate statements
(#23233).
