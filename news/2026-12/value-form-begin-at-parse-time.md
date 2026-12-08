# A value-form BEGIN at the program's top level runs at parse time

`my $x = BEGIN f()` now runs `f()` when the parser reaches it, as rakudo does,
whenever the compile-time loader takes the body (ADR-20414). It takes the
same bodies as a statement-form `BEGIN`: ones over the unit pad, the unit's
routines, imports and core names. The value is a compile-time constant in the
expression's place. When the `BEGIN` reached unit variables, the replay binds
them first, then hands out the value.

Until now any value-form `BEGIN` was a BEGIN-time prologue effect. It held
every later `BEGIN` and `use` of the unit in the prologue (ADR-17558 §7.1), so
one `my $t = BEGIN now` near the top of a file kept a whole test's BEGINs out
of parse time.

```raku
my $n = 0;
sub bump { $n++ }
my $was = BEGIN bump();   # runs at parse time: 0
say $n;                   # 0: the initializer runs after it
```

A value-form `BEGIN` stays in the prologue when it is nested (in a block, a
routine or a package body), when its body ends with one of the unit's
variables (it hands out that container, ADR-19885), or when the loader
refuses its body.
