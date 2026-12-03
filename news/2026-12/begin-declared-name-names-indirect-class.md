# `BEGIN my $name = ...` names a later `class ::($name)` at compile time

Rakudo runs `BEGIN my $name = EXPR` when the compiler reaches it, and the
variable it declares holds that value for the rest of the compile. So after
`class ::($name) { ... }`, a bareword naming the class is a known type. mutsu
ran such a `BEGIN` in the unit's prologue, after the parse. The class's name
was unknown while parsing, so a program reported its bareword as undeclared,
and `Str.AST` showed it as a call: `LocalIndirectClass().value` (#18293).

```raku
BEGIN my $name = "LocalIndirectClass";
class ::($name) { method value { 42 } }
say LocalIndirectClass.value;   # 42 (before: "Undeclared routine: LocalIndirectClass")
```

Now a bare `BEGIN my $x = EXPR`, whose initializer reaches nothing the unit
provides, runs at parse time (ADR-18342 D5). This applies to the program, and
in a `Str.AST` unit too. Its value is the variable's BEGIN-time value, which
later BEGIN-time code and an indirect declarator name read. The unit's prologue
then declares the variable with that value, so the expression does not run a
second time.
