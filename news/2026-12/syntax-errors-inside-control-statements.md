# Syntax errors inside `given`, `with`, `for` and `while` blocks name the real problem

A syntax error in the block of a `given`, `with`, `for`, `while` or `whenever`,
as in `given 1 { say 1 +; }`, was reported as "Unexpected block in infix
position" at the start of the statement. It is now the error itself, at its own
place, as in Rakudo. The same holds for an error in the condition of an `if`,
`unless` or `elsif`, such as `if (1 2) { }`.
