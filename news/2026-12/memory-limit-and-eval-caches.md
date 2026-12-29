# A memory limit no longer ends a program, and `EVAL` keeps the type caches

A program that used up its own address-space limit (`ulimit -v`, `setrlimit`)
could die with SIGABRT when mutsu started its helper thread for huge code
pages. The thread is no longer started under such a limit.

An `EVAL` of a string that declares no type no longer drops what mutsu
remembers about types. `RakuAST::Deparse::Highlight`, which runs many small
`EVAL`s, takes about half the time (#25382).
