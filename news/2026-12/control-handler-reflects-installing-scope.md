CONTROL handlers now resolve reflective lexical reads in the scope that
installed the handler. A warning raised inside a nested block can no longer
make that block's variables visible to the handler's `EVAL` or symbolic lookup.
The handler still sees later writes to its own lexical variables and the
warning site's dynamic variables.
