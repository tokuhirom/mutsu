# An undeclared bareword is reported as an undeclared routine

rakudo compiles a bareword term (`Foo`, `Foo.new`, `my $x = Zork`) as a call of a routine of that name. An undeclared one is therefore reported as an undeclared routine, in one list with the unit's undeclared routine calls. mutsu said "Undeclared name", reported only the first such term, and listed it apart from the calls (#20060):

```raku
say Strr; foo()
# ===SORRY!=== Error while compiling -e
# Undeclared routines:
#     Strr used at line 1
#     foo used at line 1
```

- **One report.** The mainline's undeclared terms now join its undeclared routines in a single CHECK-time report (`check_undeclared_symbols_with_guards`). It names every term, sorted by name, each at its last use.
- **In `EVAL`.** The same list is built through the shared `undeclared_routines_report`. The error is compile-time, so `$!.gist` is the `===SORRY!===` report with the `EVAL_N` unit and `.is-compile-time` is `True`. Before, its gist was a run-time backtrace.
- **The other spellings.** An undeclared type argument (`my Array[Numerix] $x`) reads the same way. So does `&?ROUTINE` outside a routine, reported as `ROUTINE` at the line of its use. A bare word in an export trait (`is export(WTF)`) reads `&WTF used at line -1`, as rakudo prints it.
