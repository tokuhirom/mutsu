# Calls in class bodies and ahead of nested declarations are refused before the run

Rakudo refuses some calls and names before a program starts. mutsu now does so
in three more places (#24356):

- A call in a class, grammar or module body that can never bind
  (`class A { sub f(Int $x) { }; f("a") }`). It used to die only when the body
  ran, after the statements before it. BEGIN-time effects still come first.
- A call written ahead of the `sub` it reaches, when that `sub` is declared
  later in a block or class around the call: `{ f("a"); sub f(Int $x) { } }`.
  Several `multi` candidates are judged together.
- A sigilless term used in a statement whose modifier declares it:
  `say x if my \x = 5` is `Undeclared routine: x`, also for `unless`, `for`,
  `while`, `until`, `given`, `with` and `when`.
