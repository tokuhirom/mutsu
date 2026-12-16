# A method's read of a script's mainline `my` takes the read memo

A class declared in a script's mainline closes over the mainline's lexicals: a method that reads
`$base` from `my $base = 3; class C { method m { $base } }` has that binding installed in its
frame by its capture on every call, and its `GetUpvalue` read then walked the by-name chain past
every module store to reach it.

The read memo of #18274 now serves any read that the chain answers from the running frame's env,
not only a class-body static, so this read skips the module stores as well. The method entry
also stops interning the capture's marker key on every call.

A method call that reads one mainline `my` went from 16,416 to 15,212 instructions (-7.3%,
profiling build, callgrind slope).
