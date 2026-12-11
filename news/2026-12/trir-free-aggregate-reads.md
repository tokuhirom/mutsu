# A TRIR routine reads a free array or hash

A TRIR routine that named an `@` or `%` variable of an enclosing scope was declined with "container @out is not this frame's". JSON::Fast's `to-json` helpers all push onto such a variable, the `my str @out` that `to-json` declares. These names are now read through the free-variable machinery that a free scalar already uses (`LoadOuter`, ADR-0110 §3.1). That is ADR-20992 Part B.3's read half.

The binding resolves the same way as a free scalar's: through the mainline lexical buckets and the per-activation bindings, not through whatever the caller happens to have in scope. So a routine that closes over the program-scope `@log` pushes onto that `@log` even when its caller declares a `my str @log` of its own. The aggregate itself is shared, so `nqp::push_s(@out, ...)` writes the enclosing scope's array.

JSON::Fast's helpers do not run in TRIR yet. `unpretty-positional` now gets as far as its `for` loop (B.2), and the nested subs are not entered from bytecode at all: a frame-lexical routine call (ADR-0113) does not try TRIR. That door is the next prerequisite.
