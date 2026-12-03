# Declarator slangs run their actions at parse time, in the program's interpreter

A slang that overrides a declarator (`routine-declarator`, `package-declarator`, as Qwiratry's
`mold` and `wrapper`, Grammar::BNF and EEL's `pattern` do) now runs its actions where rakudo
runs them: when the parser reaches the production, in the interpreter that runs the program. They
no longer start the activation interpreter, and the program no longer replays them when it runs
(ADR-19959 §7, ADR-19903).

Code such an action compiles at parse time (`.meta-object` of the block it was given) is code of
the program at the production's position:

- It belongs to the program's unit, so it sees the operators and routines the program imported.
  A top-level `use` imports at parse time, including a module whose operators the parser
  registered for the `use` (ADR-17558 §7.19).
- A variable an enclosing block declares is read and written through that block's latest frame
  when the code runs, as rakudo's compile-time closures are. A Qwiratry `wrapper` sees a `my` of
  the subtest that declares it, on every run of that subtest.

A package whose body ran a declarator action composes when the parser closes it, also when the
parse ran the action in an attempt it backtracked from. A top-level `use` whose module exports
routines now really imports at parse time: before, a check mistook the names the `use` itself
registered for the program's own declarations and skipped the import.

The assertions #20030 set aside are back. Qwiratry, Grammar::BNF and EEL match rakudo.
