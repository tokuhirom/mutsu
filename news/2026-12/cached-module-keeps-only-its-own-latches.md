# A cached module no longer carries its first importer's compile latches

Compiling code that mentions `EVAL`, `callframe`, `callsame` and the like sets
process-wide latches that turn slower, more careful paths on. The cached
bytecode of a module stored the current value of those latches, so a program
that had set one before loading, say, `Test` left it in `Test`'s cache entry,
and every later program that used `Test` ran with it set.

An entry now records only what the module's own compile set. This also ends the
occasional extra test in `roast/S12-construction/destruction.t`, whose outcome
depended on which program had loaded `Test` first.
