# Calling a C function costs about half as much

A call of an `is native` routine (#22471) used to look the routine up again on
every call, behind every other way a name can be called, and to read each
attribute of upstream NativeCall's `Native` role under a lock of its own. A
call site now remembers the native routine it reached, and re-checks only what
can change without a declaration: a lexical `&name`, a `.wrap`, the package and
the arguments. The attributes are read together.

`$x ~~ CArray[num64]` takes the short path for type tests again. The op that
#23159 put between a type name and its subscript had hidden that shape from it.
