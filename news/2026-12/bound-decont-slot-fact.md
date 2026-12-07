# Array and Hash binds answer itemization from their slot value

An `@` assignment from a scalar variable asks whether that scalar was bound
directly to an aggregate. For a local that only its own compiled body can
name, an Array/List or Hash already carries the answer in its itemization
tag. The `ItemizeVar` opcode now carries the compiler-resolved source slot and
reads that tag. Other value kinds and scopes continue to use the existing
environment marker.

The env-free `:=` declaration lane also leaves Set, Bag and Mix values bare.
Its old readonly binding cell itemized them before the marker writer could
see the bind, so a fresh process incorrectly kept each as one array item.

The tag travels with the binding's value through assignment, frame snapshots
and cross-frame writes. The focused test covers successive calls, rebinding,
shadowing and a capture. This is an ADR-0097 stage 4 slice for #8087; the
remaining value kinds and by-name paths still use the `BoundDecont` namespace.
