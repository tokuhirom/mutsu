# Two more slang uses activate in process

Two shapes still activated their slang in the separate activation interpreter.

**A slang module used again with other arguments.** An `EVAL`'s
`use WordsDecl 'x'` after the program's `use WordsDecl <x y>` found the module
already loaded. The parse-time loader then returned without running its export
hook for the new arguments. The loader now runs the hook again for a `use`
whose arguments no activation was recorded for, as rakudo runs it once per
`use` statement.

**A `use` after `use lib '...'; BEGIN { ... }`.** A `use lib` of literal paths
counted as an effect left to the BEGIN-time prologue, which held every later
`BEGIN` there, and with it every `use` after that `BEGIN`. Its path is applied
when the parser reaches it, so it no longer counts. A `BEGIN` that reads
`$*REPO`, the chain the `use lib` extends, still stays in the prologue (#17558).
