# Atomic operations in a module change the module's own variable

`$v⚛++`, `cas($v, …)` and the other atomic operations in a routine of a module
changed the `$v` of the program that called the routine when it had a variable of
the same name. They now work on the module's (or the class body's) own variable, also from a sub declared inside the routine.

Reading an `atomicint` of an enclosing scope is faster, too.
