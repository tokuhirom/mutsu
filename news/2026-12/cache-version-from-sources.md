# The precompilation cache no longer has a format number to bump

Every change to an AST node, a value or an opcode had to raise
`CACHE_FORMAT_VERSION` by hand. All such pull requests edited the same line, so
they conflicted with each other, and a forgotten bump went unnoticed.

The cache's version stamp now holds a hash of the sources instead, made by the
build scripts of `mutsu-core` (the parser and the data model) and `mutsu` (the
compiler and the runtime). It changes with any edit of those sources. The
executable's modification time stays in the stamp. The hash covers the cases in
which two builds share that time: packagers that set a fixed date, a file system
that reports none, and a program that loads a replaced `libmutsu_capi.so`.
