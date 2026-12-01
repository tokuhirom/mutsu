# Readonly call arguments are decided by the compiler

Three kinds of `$` variable have no container of their own: one bound to a
value (`my $i := 5`), a readonly alias (`my $y := $p` for a readonly
parameter `$p`), and a readonly pointy `for` parameter (`for @a -> $x`). A
call argument naming one is now compiled as a plain value with no rw arg
source. A readonly `$` parameter was already compiled this way (#13782). So
an `is rw` parameter refuses the argument, and a multi's `is rw` candidate
does not match it, without the callee asking the caller's environment by
name. Before, the call site emitted `WrapVarRef` plus a slot source, and
stage 1's run-time check (#19731) or the binders' by-name readonly probe
refused it.

The verdict of a declaration is kept in its lexical scope frame. A nested
block's shadow, the end of that block, and a closure that captures the name
all see the right binding. The verdict holds only while nothing rebinds the
name. A whole-unit scan collects every `:=` target, including those after
the call (`loop { inc($i); $i := $c }`) and those inside closures. A body
that can reach lexicals by computed name (`EVAL`, `MY::`, `OUTER::`,
`::(...)`) keeps the run-time route for all its names.

`t/vm/binding/rw-arg-readonly-sources.t` pins rakudo 2026.11's answers for
these sources, the rebind and shadow cases, and the forms that must stay
writable. This is stage 2a of ADR-19693.
