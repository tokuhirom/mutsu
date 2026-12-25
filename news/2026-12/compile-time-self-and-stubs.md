# `self` without an object, a stub and a surplus argument are compile-time errors

A `self` in a class body, a routine or the mainline, a stub that nothing
defines (`class A { ... }`), `class A is A { }` and `f(1)` for a `sub f { }`
stop the program before it runs, as in Rakudo. They were reported when, or
after, the program had got there. `proceed` outside of a `when` says "proceed
without when clause", and it can be an operand (`$done and proceed`).
