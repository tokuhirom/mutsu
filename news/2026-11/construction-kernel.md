# A construction kernel per class shape and named-argument key set

`Class.new(name => value, ...)` and `self.bless(...)` walked every attribute
of the class on every construction, re-deriving from the class plan which
named argument provides it, which initializer it has, whether it seeds or
inits, whether it needs a fresh container. For a plain class those answers
depend only on the class shape and the argument keys, so they are now planned
once (`runtime/ctor_kernel.rs`, ADR-19399): a template attribute map with
every unprovided attribute already seeded, the attributes that get a fresh
`Array`/`Hash` per instance, and the slot each argument key fills. A
construction clones the template, writes the provided values, makes the
instance and runs TWEAK as before.

The kernels live in the class's `NativeCtorPlan`, so whatever drops the plan
drops them, and the memo key is the key *set*: a `|%_` spread in a user `new`
passes the keys in hash order, which differs per call. Everything the kernel
does not express -- a BUILD, a non-literal initializer, a `where`/subset/smiley
attribute, a typed aggregate, a value that is `Nil`, lazy, a Proxy or of the
wrong type, an unprovided required attribute -- takes the general path with
nothing written.

bench-ctor's construction went from 162.4k to 149.6k instructions and from
123 to 118 allocations (#19399).
