# A core `++` that wins against a user multi steps the variable's container

A user `multi prefix:<++>` (or `postfix:<-->`, ...) turns `++$x` into a call, and when the
core candidate wins the call site runs the increment itself. That store wrote the variable by
name (env, the local of the same name, a hand-walked sigilless alias chain) and queued a
by-name writeback for the call site to drain, so it missed the containers the binder now
hands out (ADR-19693 D1):

```raku
multi prefix:<++>(Str $x) { "user" }
sub f($x is rw) { ++$x }
my $r = 1; f($r); say $r;   # 2 (was 1)
sub g(\t) { ++t }
my $s = 1; g($s); say $s;   # 2 (was 1)
```

The whole-variable operand now steps through the increment opcodes' own body
(`exec_scalar_incdec_named`), which reaches a promoted rw cell, a sigilless alias, a captured
outer, a Proxy, a state or package variable exactly as `++$x` without the multi does. That
removes `store_core_increment_result` and `propagate_incdec_sigilless_alias`, a second copy of
the store, and the by-name writeback of this producer in the frame path (ADR-19693 stage 5).
Only the re-entrant path, which has no frame, still writes by name.

A named sub stepping a mainline variable through such a multi still loses steps after the
first; that is a free-variable read issue of its own, #20869.
