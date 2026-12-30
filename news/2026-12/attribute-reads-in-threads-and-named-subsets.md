# A deadlock between attribute reads and stores, and `UInt :$d` on a repeated call

Once any attribute had been bound to a value, a store to a `$!` attribute read the
attributes under a lock it already held. With a store of another thread waiting
between the two reads, all of them stopped (AttrX::Mooish).

A call site that repeats a call with a named argument did not check the value again
when the parameter's type was `UInt`: `f(d => 1)` followed by `f(d => -1)` at the
same place passed the `-1`. It does now, `method new` included (Peptide::Mass).
