# A bare word in a JIT loop body skips the interpreter dispatch

`Dog` in `my $dog = Dog.new(...)` inside a hot `for` body is a `GetBareWord`
op. The JIT compiled the body, but ran this op through the generic `step`
shim: an `exec_one` call, its dispatch prologue and the opcode-group match,
before the site's type-object memo answered.

`vm_jit_bareword_step::bareword_step` now takes the memo hit directly. It does
the same source-line bookkeeping before it and the same writeback drain after
it as the interpreter arm, through `push_bare_word_memo_hit`, the arm's own
first step, split out of `exec_get_bare_word_op` for the purpose. A miss, the
only path that resolves the name and so the only one that can call a routine
or raise, still runs through `step` unchanged. This is part of the
`bench-class` work in #19293.
