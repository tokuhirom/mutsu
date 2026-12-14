# A loop whose branch declares a `my` is no longer rejected by the JIT

An `if`/`else` branch body that declares a block-local `my` compiles to a
`BlockLocalScope` op, which runs the body itself and continues after it. The
JIT's support scan did not know the op, so it rejected the whole loop body
around it, and the loop ran on the interpreter on every iteration. LLM::Chat's
JSON string escaper is one such loop: its `if $c >= 0x10000 { my int $base = ...
}` branch kept the entire per-character loop out of the JIT.

The scan now admits the op. A dedicated shim runs it the way the interpreter
arm does (`exec_block_local_scope_op`), and the generated code continues at the
end of the branch body, which the scan registers as a branch target. A `next`,
`last` or exception raised inside the branch is parked like any shim's error,
and the loop around the JIT body handles it as it handles one from an
interpreted iteration.

The escaper loop now runs in the JIT, but it is no faster yet: 16.3k to 16.1k
instructions per character (callgrind slope). Its cost is in the per-op work
itself, mainly the per-iteration `my int $c = ...` declaration (#18034). Removing
the rejection is the prerequisite for any JIT-side improvement to such loops.
