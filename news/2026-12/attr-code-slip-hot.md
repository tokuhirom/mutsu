# `&!f(|@args)` runs in compiled methods

A method that passes an array on to a code attribute (`&!f(|@args)`) stopped
at the `|@args` every time it ran compiled and finished in the interpreter.
The slip and the call are now steps of the compiled method, and a small
closure gets the elements directly, without a call frame. Callees that bind
the elements' containers (`is rw`, `is raw`, `\x`) still go through the
ordinary call.
