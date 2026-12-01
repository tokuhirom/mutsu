# The startup text layout no longer drags in 10 MB of unused clone copies

`linker/startup-text.ld` (#19197) gathers the functions interpreter start-up
executes into `.text.mutsu_startup`, so a short program faults in few windows
of mutsu's code. Its patterns are hash-free so they survive rebuilds, and that
was the leak. A function inlined into many codegen units has one local copy
per unit, and its single pattern matched all of them. `<Stmt as Clone>::clone`
alone had ~150 copies (2.6 MB), and `Expr`'s `clone` and the drop glue of both
added several MB more. The section held 12.9 MB of code that start-up mostly
never runs, and the functions it does run were spread across all of it.

`scripts/gen-startup-layout.py` now leaves out a pattern that matches more
than four functions, and the regenerated layout gathers 2.6 MB. On a local
plain release build, `say "hello"` takes ~62 fewer minor page faults
(968 → 907) and its peak RSS drops from 27.7 MB to 20.9 MB (#19798).
