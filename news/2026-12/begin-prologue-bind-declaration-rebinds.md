# A binding declaration before a BEGIN-time statement reaches class methods

`my &f := -> { "x" }; class K { method m { f() } }` broke once a BEGIN-time
statement (a `constant`, a `use`, an anonymous class) came later in the file:
`K.m` saw the `Callable` type object, and `my $x := 42` read back as `Any`.
The BEGIN prologue declares the variable early and registers the class in
it; the run-time half then re-ran the whole binding declaration, which gave
the slot a fresh container the methods never saw. The run-time half is now a
bind of the already declared variable (`$x := 42`), as rakudo binds at run
time the container it declared at compile time (#22174).
