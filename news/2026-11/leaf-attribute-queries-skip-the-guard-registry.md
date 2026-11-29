# Leaf attribute queries skip the read-guard registry

Every scalar store of an object -- `my $dog = Dog.new(...)`, `$a = $obj` --
asks whether the value is an Array or Hash subclass, whose itemization has to
be recorded for `.raku`. That probe was two `contains_key` calls, each taking
a full `AttrReadGuard`: the read lock plus two thread-local round trips to
register and unregister the guard in `HELD_READ_CELLS`, the registry that
lets a write made *during* a read defer instead of self-deadlocking.

A query that only sees `&AttrMap` cannot write through the object while it
holds the lock, so nothing can need deferring. `InstanceAttrs::peek` runs
such a query under a plain read lock, and `contains_key` and the itemization
probe (one lock for both keys) use it.

On `bench-class` the probe went from 153 to 81 instructions per store, 2.45M
instructions (0.7%) of the run.
