# Text::CSV's slang and `Str.AST($slang)` activate in process

Two more slang activations moved off the separate activation interpreter into
the program's own (#17558).

**A slang `use` inside a scanned module's own `use`.** When the parser scans a
module to predict its exports, and that module `use`s another one, the parser
scans the second module too. The inner scan found the loader switched off by
the outer scan. So it assumed nothing would load the slang at parse time and
activated it in the activation interpreter. Text::CSV's `use Slang::Tuxic` did
this. The inner scan now takes the outer scan's answer.

**`Str.AST($slang)`.** Rakudo parses the string with `L10N::<$slang>` `use`d
for the sub-parse. mutsu now loads that module through the interpreter's
compile-time loader, like any parse-time `use`. A missing module now raises
`X::CompUnit::UnsatisfiedDependency`, as on rakudo.
