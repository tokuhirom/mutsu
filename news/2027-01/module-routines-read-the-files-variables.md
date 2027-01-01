# A module's routines read the file's variables, not the caller's

A routine of a module or package that names a `my` variable of the file took the variable of
the block that called it when that block had one of the same name:

```raku
my $z = 3;
module M { our sub g { $z } }
{ my $z = 600; say M::g() }   # 3, was 600
```

The routine now holds the file's variable, as a routine of a class and one outside a module do.
This covers arrays, hashes and code variables, writes and `:=`, parameter defaults, `where`
clauses, nested routines, closures, `EVAL` in the routine, and the same program run by `EVAL`.
