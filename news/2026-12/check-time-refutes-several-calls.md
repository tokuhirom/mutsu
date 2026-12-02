# Every call that can never bind is reported at compile time, not just the first

mutsu refutes, before the program runs, a call it can prove will never bind,
such as `sub f(Int $x) {}; f("a")` (#18874). Like rakudo's optimizer, it now
reports every such call it finds. Several of them form one `X::Comp::Group`
under a single `===SORRY!===`, each with its own `at FILE:LINE` and snippet.
Previously it stopped at the first, so fixing that call only revealed the
next one on the following run.
