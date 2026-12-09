# A sigilless or `is raw` parameter over an `@`/`%` variable drops its name writeback

ADR-19693 stage 4 continues: the `@`/`%` sharing that #20800 gave plain
`@q`/`%p` parameters now covers `\v` and `$v is raw` too. A sigilless or raw
parameter whose argument is an `@`/`%` variable, given directly or relayed
through an `@`/`%` parameter, holds that variable's own Array/Hash node. A
store through it, `v = LIST` included, is the node's in-place STORE, so every
alias of the variable already sees it. The binder still queued a by-name
writeback for it.

Now it checks after the bind whether the parameter holds its root
variable's node. If it does, the writeback entries are dropped. A parameter
the body applies `does` to keeps its writeback, because the rebless is a new
Mixin value (ADR-14144).

Measured with a gdb breakpoint on `apply_rw_bindings_to_env`, calls with a
non-empty writeback list fell from 8 to 0 in
`sigilless-param-aliases-caller-array.t`, from 24 to 6 in
`raw-param-nested-writeback-dedupe.t` and from 4 to 0 in
`sigilless-param-keeps-source-array-type.t`. Pinned by
`t/routines/signature/sigilless-param-binds-caller-aggregate-node.t`.

The work also turned up #20802, which `main` already had: a typed store that
fails through a sigilless parameter still refills the caller's array.
