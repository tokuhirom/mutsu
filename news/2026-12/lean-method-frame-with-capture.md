# A method that reads its declaring scope runs on the lean method frame

A method of a class declared in a script's mainline or inside a routine closes over that scope.
Such a method never ran on the lean method frame, which skips the general binder's bookkeeping
for simple methods: the eligibility test turned away every method with a capture.

The lean frame now installs a declared method's capture into its env the same way the fast
binder does, so a method that only reads its declaring scope's lexicals (and meets the lean
frame's other conditions) takes it. A method added through `.^add_method` keeps the full binder.

A method call that reads one mainline `my` went from 15,248 to 12,488 instructions (-18.1%,
profiling build, callgrind slope) (#18274).
