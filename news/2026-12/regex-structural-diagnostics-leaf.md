# Move structural regex diagnostics below the runtime parser

The structural regex parser now obtains its syntax exception constructors
from a runtime-free module. This keeps error types, messages and grouped
compile-time diagnostics intact while preparing the parser to move below the
main parser layer.
