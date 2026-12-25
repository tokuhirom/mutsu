# A default that can never bind is refused in methods, blocks and `EVAL`s too

`sub f(Int $y = "abc") { }` was a compile error, but the same mistake went
unnoticed until a call in a method (`method m(int $y = "x") { }`), with a
subset the same `EVAL` declares, or when the default was a `constant`. The
declarations in scope are now looked up, so all of them are refused at compile
time: `Default value 'x' will never bind to a parameter of type Int`.
