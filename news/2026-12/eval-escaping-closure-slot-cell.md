# A closure an `EVAL` lets escape shares the caller slot's cell

When an `EVAL`'d snippet creates a closure that escapes (`EVAL q[$cl = { $w }]`),
the caller's `$w` is promoted to a shared cell in the env, so a later write by
the caller reaches the closure (ADR-0055). The caller's local slot kept the
plain value, which breaks the ADR-0097 §15 env/slot invariant. A debug build
asserted on the next read (`GetLocal fast path taken while the env overlay
holds a container`), and a release build could read a stale value. The
promotion now logs the name for the `EVAL` carrier, whose call site moves the
cell into the caller's slot. It is the same path a closure that writes the
lexical already took (#20858).
