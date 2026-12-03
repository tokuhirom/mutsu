# `use M &handler` hands the module the program's own routine

A `use` can pass a routine of the importing program to the module's `sub
EXPORT` (`use NumishHandlerSlang &integer`). Such a `use` used to wait for run
time, because the routine did not exist yet while the program was parsed. When
the module activated a slang, mutsu ran it in the separate activation
interpreter and rebuilt the routine there from the text of its declaration.

Rakudo has installed every routine by the time its parser goes on. mutsu now
installs a routine of the program's top level when code that runs during the
parse needs it, which today means a `use` passing it. The module's `sub EXPORT` gets that
routine at parse time, a slang it activates runs in the program's own
interpreter, and when the program runs it keeps that same routine rather than
declaring a second one (ADR-19959 slice 1, #17558).
