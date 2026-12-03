# A type argument cannot name a type declared further down

rakudo resolves a type argument where it is written. So a type the unit declares later is not visible yet, and `class A { has Array[B] $.b }; class B { }` is the compile-time report "Undeclared routine: B used at line 1". mutsu collected every type the unit declares before judging any use, so it accepted the forward reference (#20084).

The type-argument scan (`TypeArgs`) now follows source order:

- a type the unit declares becomes visible at its declaration, or at a forward stub (`class B { ... }`);
- it is visible inside its own body (`class A { has Array[A] $.next }`);
- one declared further down is not, even though the registry may already hold it.

The rule is the same in the mainline and in `EVAL`.
