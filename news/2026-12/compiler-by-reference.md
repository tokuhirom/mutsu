# Compiling no longer copies the compiler

Each compile of a unit, closure or routine body moved the compiler's whole state (about 10 KB)
twice: once into `compile` and once more into the unit compile inside it. The compiler is now
driven by reference. A short `EVAL` also no longer gathers the caller's term names when the
string uses only literals and operators. Together they save about 3% of a Brute-force-style
`EVAL` (#22586), and every program compiles a little faster.
