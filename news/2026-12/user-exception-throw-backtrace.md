# A user exception thrown with `.throw` carries its throw site

`.throw` writes the frames of its throw site into the exception, so its
`.backtrace` lists them. mutsu decided what counted as an exception by the
class's spelling: `Exception`, `X::*` or `CX::*`. Two kinds of user class
fell outside that test:

- a class like `class E is Exception`;
- an `X::` class declared inside a package, whose full name is
  `Pkg::X::Denied`.

Either was thrown with an empty backtrace. Rakuish locates a refused
operation (`X::Rakuish::*`, declared in its `Rakuish::Result` module) by
reading the exception's `EVAL` frame, so `t/82-errors-recall.t` lost the
"（第 1 格第 1 行）" location (#19244).

The throw site is now recorded for any instance whose class's MRO contains
`Exception`. That file is back to its one accepted divergence (test 52, the
rakudo backtrace shape).
