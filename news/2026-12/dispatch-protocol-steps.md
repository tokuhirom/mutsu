# One set of dispatch protocol steps for every method entry

ADR-21132 slice 2b. Junction autothreading, `Failure` handling and `Nil`
absorption run before any method is chosen, as in Rakudo's dispatcher. mutsu
kept a copy of them in the `CallMethod` opcode, another in `CallMethodMut`,
a third in `call_method_with_values` and two in the hyper-method leaf, at
different points of each entry, and the copies had drifted apart.

They are now one ordered function, `dispatch_protocol_steps`
(`src/vm/vm_dispatch_protocol.rs`), whose steps are named once in the
`ProtocolStep` enum. Each entry calls it once, at the same point: after the
receiver is normalised and before the proto, accessor and plain-method lanes.

The drift had produced wrong answers, and they are fixed:

- `$f.?nosuch` on an unhandled `Failure` explodes it, as in Rakudo. An
  inline receiver (`f().?nosuch`) used to answer `Nil`.
- `(Nil,)».Num` warns "Use of Nil in numeric context" and answers `0`, as
  `Nil.Num` does. The hyper leaf used to read its own list of the names `Nil`
  absorbs and answered `Nil`.
- `call_method_with_values` threads a junction argument by the same rules as
  the opcodes: a `Mu` parameter or a method that takes its argument whole
  (`push`, `grep`, `ACCEPTS`, ...) gets the junction itself.
- A junction argument to a built-in `ACCEPTS` or `can` threads
  (`5.ACCEPTS(1 | 5)` is `any(False, True)`, `$d.can(any(...))` asks each
  name), as in Rakudo; the opcodes used to pass it whole and fail to bind.
- A multi method threads a junction argument that no candidate able to bind
  the call takes whole. `$o.m("a" | "b", "c" & "d")` with candidates
  `(Int)`, `(Str, Str)` and `(Str)` used to stop threading the second
  argument, because the one-parameter candidates were counted as taking it.
