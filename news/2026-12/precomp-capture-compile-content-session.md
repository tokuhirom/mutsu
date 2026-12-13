# A module with a `state` sub caches content-addressed parameter chunks

A module that declares a `state` sub is compiled twice when it loads. The
first compile captures the shared sub bodies (`capture_module_compiled_fns`),
and the second compiles the mainline that the bytecode cache stores. A
parameter's compiled chunks are shared by every copy of its AST node, so the
first compile filled them and the second compile reused them. The first
compile ran under a process counter session, so the cached compile carried ids
that mean something else in a later process (#21821).

`MUTSU_PRECOMP_VERIFY=1` reported it for CSS::Writer, whose BEGIN-time
`constant` shifts the counter between the cold and the warm run: the warm run
stopped with status 70. A spurious anonymous `state %` that the parser hoists
for a `-> % (...)` sub-signature made CSS::Writer look like it declares a
`state` sub.

A cacheable load now runs the capture compile under its own content-addressed
session, derived from the module's identity like the mainline's but salted,
so the values it mints are the same in every process and never coincide with
the mainline compile's.
