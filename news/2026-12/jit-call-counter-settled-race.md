# The JIT call counter no longer overflows when threads settle a chunk

A chunk's JIT call counter holds `u32::MAX` once the chunk reaches its final
tier. Threads that called the same routine at once could read that sentinel
between their check and their increment: a debug build then panicked with
"attempt to add with overflow" (seen as an intermittent internal error in
`t/vm/codegen/jit-int-kernel.t`'s threaded `fib`), and a release build wrapped
the counter back to 0 and later recompiled the settled chunk. The check and the
increment are now one atomic step that leaves a settled counter alone (#21506).
