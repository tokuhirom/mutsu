# Method call caches stay on under `try`

A `try` block used to switch off every method-site cache, planned call and
specialized body for everything that ran inside it, including routines it
merely called. `try` only fatalizes the calls written in its own body, and
every Failure explosion check already follows that lexical scope, so the
caches now test the lexical fatal state instead. A planned call replays the
callee with the callee's own `use fatal` state.

Specialized method bodies also cover more code: an `@!attr.tail`-style read
of a list attribute, an accessor call that turns out to be a real method,
and a call site the frame never planned are now handled in the body.

On the trapezoidal rule of the 1D-integrals benchmark, instruction counts
drop by 31% for x² and 25% for 1/√x.
