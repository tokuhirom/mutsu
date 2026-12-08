# Routines that call a code value take the light call paths

A routine whose body calls a code value (`sub run(&c) { c() }`, `$code()`)
always took the full call path, even when it creates no closure of its own.
ADR-20479 left open whether such a call needs the full frame at all. It does
not: the light paths now give such a body a frame of its own, named after the
routine, as they already did for a body that creates closures. A control
exception raised by the called code, such as a closure's `return` or a `CATCH`
that answers with `return`, unwinds through it exactly as through a full frame.

The light-named path also binds a plain `&c` positional parameter next to a
named one. A typed `&` parameter (`Int &x`) constrains the passed routine's
return type, which only the general binder checks, so it keeps the full path.
This bug showed up once such bodies became light.

Per call, on a release build: `sub h(&g, $x) { g($x) }` went from about 33,000
to 13,000 instructions, and a routine whose rarely taken branch calls a closure
went from about 20,800 to 8,000.
