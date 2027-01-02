# A class body uses the variables it imports, and an EVAL cannot change a constant

`use` in the body of a class, a role, a package or an `augment` binds the
variables that the module exports in that body, whatever the program calls its
own variables (#26147):

```raku
my $n = "prog";
class C { use Counter; method inc { $n++; $n } }   # Counter exports `our $n = 1`
say C.inc;   # 2
say $n;      # prog
```

Before, the method read and wrote the program's `$n`. A `role R[::T]` binds them
for each of its types, and the routines of a module file without a `unit`
declaration share the file's `our` variables with the code that imports them.

A store that an `EVAL` makes to a `constant` of the program, or to a term bound
to a value, is refused also when a loaded module declares a constant (#26150):

```raku
use NativeCall;
constant c = 4;
try { EVAL 'c = 7' };
say $!.^name, c;   # X::Assignment::RO4
```
