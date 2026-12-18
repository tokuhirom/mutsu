# Loading a module no longer slows down every operator in the program

When a module can export candidates for a built-in operator (a
`multi infix:<+>`), only the scope that `use`s it may see them. mutsu puts a
lookup prefix in front of each operator in such a scope. Until now it did so
after any `use` of a module, whatever the module exported. Under
`use JSON::Fast` or `use NativeCall`, every `+`, `*`, `~` and `eq` carried
the prefix. No call kernel, loop kernel or JIT call arm accepts that prefix,
so one `use` at the top of a program turned all of them off.

The compiler now adds the prefix only where a `use` in scope may bind that
operator. That is the case when the module's export list, which the parse
learned by loading the module, names it. When the export list is not known
(a conditional `use`, a module the parse did not load), the prefix stays as
before. After `use NativeCall` only `[ ]` subscripts keep it, since
NativeCall exports a `postcircumfix:<[ ]>`.

A loop calling `method m($y) { $!x * $y + 1 }` under `use NativeCall` went
from 11,467 to about 2,400 instructions per iteration, the same as with no
`use` (ADR-22620).
