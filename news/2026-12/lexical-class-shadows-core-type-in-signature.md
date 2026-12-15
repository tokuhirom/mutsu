# A lexical `Int` class in a signature names that class

A parameter or `-->`/`returns` type spelled like a core type that a lexical
class shadows (`my class Int { }; sub g(Int $p)`) now names the lexical class,
as a `my Int $x` declaration already does. Before, the core type was checked,
so `g(5)` bound. It now dies with `X::TypeCheck::Binding::Parameter` at run
time (Rakudo already rejects that call at compile time) (#22349).
