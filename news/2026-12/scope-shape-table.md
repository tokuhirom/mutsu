# A table of scope shapes is tested against Rakudo

Which declaration does a name mean? `scripts/scope-shapes.py` writes 290 small programs that
cross the kind of declaration (`my`, `our`, `state`, `constant`, a class, a parameter ...), the
scope it is made in (a block, a loop, a routine, a class body, `EVAL` ...) and the use (direct, in a
closure, in a string, in a regex, after a store, after the scope has ended ...). What Rakudo prints
is committed next to each program, together with the lines mutsu still gets wrong: 35 programs
today. `t/vm/scope/scope-shapes-*.t` fail when another line goes wrong, and also when a listed line
has become right, so the list can only shrink (ADR-23781, step 1).
