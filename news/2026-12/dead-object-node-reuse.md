# A dying plain object's memory is reused by the next construction

When the last reference to an ordinary object goes away (no DESTROY, no other
handle, no weak handle), its attribute values are released as before, but its
heap node is kept on a small per-thread list filed by class layout. The next
`.new`, `nqp::create` or constructor of a class with that layout rewrites the
node in place instead of allocating a new one (ADR-22816, #22816).
`MUTSU_INSTANCE_RECYCLE=off` turns this off.

An `nqp::create` loop went from about 76 to 46 ns per object, a bare
`Class.new` loop from about 151 to 135 ns.
