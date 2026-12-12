# Slip, hyper and JSON coercions call `.list` through the compiled resolver

The VM calls `.list` on its own in several places: `|$obj` slips an object through its own
`list`, a hyper over a buffer-backed positional (NativeCall's `CArray`) reads its elements
through `.list`, and `Rakudo::Internals::JSON.to-json` reads a Positional or Associative object
the same way. `+$range` likewise numifies a Range through its `Numeric`. All of these used to
call the method by name through the runtime dispatcher. They now dispatch through the compiled
method resolver, so an inherited or multi `list` runs as compiled bytecode through the method
caches. The `TODO: compile to bytecode` marker on the slip path is gone. The slow-path ratchet
drops by five. Part of #20195.
