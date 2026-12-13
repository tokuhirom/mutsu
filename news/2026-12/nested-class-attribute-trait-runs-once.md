# A class declared in code runs its attribute traits once, at compile time

A class declared inside code (a loop body, a sub) is composed at compile time
by its shell, and registered again in place on every entry of the enclosing
code. The shell used to drop the attribute traits, so they ran at run time on
each in-place registration, after the bodies of the roles the class does had
already run in the shell. For `for ^2 { class C does R { has $.x is ord(1) } }`
rakudo prints `trait 1`, `body for C`, then the loop; mutsu printed the role
body first and the trait once per iteration.

The nested shell now runs the attribute traits when their handlers are in
scope at compile time, before it runs the role bodies. The in-place
registration does not dispatch them again. It reads CORE's effects (`is rw`
and friends that a handler re-dispatched to) off the attribute's stored
meta-object, adds again the methods the traits added through the MOP, and
queues the `compose` hooks the traits mixed in, which run at the real
declaration like a class trait's HOW hook (#21944).
