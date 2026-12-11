# A role body `BEGIN` in a package body writes the program's lexicals

A `BEGIN` in a role declared in a `package`, `module` or `grammar` body lost
its write to a variable of the program: `my $n; module A { role N { BEGIN $n
= 4 } }; say $n` said `(Any)`. The `BEGIN` ran, and the role's declaration
ran its replay, which wrote the variable into the env by name and queued a
caller-variable writeback. A class declaration claims that writeback into its
frame's slots right after its body's statements run; a role declaration did
not, and a package body's exit restores only the slots the body itself names,
so the write never reached the variable's slot. A role declaration now claims
it after running its body's `BEGIN`s, as a class does.

Closes #21008.
