# A module sub's own `my @v := ...` no longer meets the file's `@v`

In a module with a typed file variable (`my Int @v`), a sub that declared its
own `my @v := ["x"]` died with `X::TypeCheck::Binding`, or its array took the
file variable's type. The same held for hashes, for inner blocks and for nested
subs. The declaration's own type decides now.

A `my %v := {...}` or `my &c := {...}` inside a block of a module's sub also
replaced the contents of the file's `%v` or `&c`. It stays in its block now.
