# An implicit-topic `for` body reads `$_` from a frame slot

ADR-19613 D1 covers a `for` block's implicit topic as well as `given`/`with`.
A topic loop (`for @a { ... }`, no signature) whose body passes the `given`
slice's allow-list (`given_topic_slot::topic_slot_closed`: no `when`, regex,
closure, `EVAL`, `CALLER::`, nested `for` or write to `$_`) now gets a fresh
`__mutsu_for_topic` local. Its `$_` reads compile to `GetLocal`, and the loop
stores each item there instead of inserting `_` into the env and restoring it
on exit.

Unlike the older `topic_slot_only` loops, such a body may hand `$_` to a
callee that writes through it (`for positional.list { jsonify($_) }`), so the
slot holds the element's own cell when the element has one, and `WrapVarRef`
passes that cell on. A read-only plain item (a literal list's) is passed as a
bare value, so a sigilless callee's write dies as in rakudo. Loops over a
tagged source, whose by-name writeback reads the env's `_`, and programs that
read lexicals by run-time name keep the env binding as a mirror.

A callee's `CALLER::<$_> := $v` / `nqp::bindlexdyn('$_', $v)` now also reaches
the caller's innermost active topic slot, for a slot-closed `given` as well as
a `for`; before, the caller kept reading its old topic.

`BENCH_DET` `bench-json-fast-encode`: 338.95M -> 334.21M Ir (-1.4%),
`+jit` 342.78M -> 338.63M (-1.2%).
