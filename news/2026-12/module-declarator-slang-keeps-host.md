# A module's declarator slang composes its packages again

#20133 runs the actions of declarator slangs in process at parse time. Only the program's own
parse composes a package when the parser closes it, though. A module that declares its packages
with a declarator slang (Qwiratry's `Aggregate::Sum` and its `aggsub`) then ran all of its actions
before any of its packages composed. The first package collected every package's routines, and
`Sum.new` died with "No such method 'new'". Qwiratry's aggregate tests failed.

A declarator slang used while a module compiles now keeps the activation interpreter's host and
the module's replay, as before #20133. The program's own declarator slangs stay in process.
