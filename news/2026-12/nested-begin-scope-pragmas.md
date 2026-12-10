# A nested BEGIN runs at parse time under the pragmas of its scopes

A lexical pragma in a scope inside the unit's top level (`sub f { use fatal;
... }`) counted as an effect of the BEGIN-time prologue, so every later
nested `BEGIN` of the unit stayed in the prologue behind it (ADR-20786). The
prologue never runs such a pragma where it stands, though: it repeats it at
the head of each lifted `BEGIN` of the scope (ADR-0134, slice 2).

The parse-time loader now does the same. The parser records the repeatable
pragmas of each scope (`parser::scope_pragma::repeat_of`, moved down from
the prologue's walker so both layers share one classification), and the
loader puts them at the head of a nested `BEGIN`'s body, whose block switches
them off again on exit; a bare `BEGIN` gets a block for it. Such a pragma is
no longer a prologue effect. A pragma that changes later declarations (`use
fatal`, `use variables`, `use dynamic-scope`) still keeps a `BEGIN` whose run
copies a routine, token or variable of its scope, since the copy does not
record whether its original followed the pragma.

`t/control/begin-prologue-inner-pragmas.t` now keeps 6 BEGINs, down from 12
(#20166). Found on the way: `use newline :crlf` does not change `"\n"` in a
string literal (#20836).
