### An inlined TRIR call records its call site's line

When the TRIR tier inlined a routine call (ADR-8673 D2), the callee's
deferred routine-stack entry took whatever line was current, which was the
line where the caller itself had been called. `callframe(N).line` for the
calling frame, and a backtrace through it, then named the wrong line. An
inline region now carries its call site's line and adopts it on entry, as an
ordinary TRIR call does (#22111).
