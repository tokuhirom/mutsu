# Whether an instance gets a DESTROY is decided when it is built

Every user instance took part in `DESTROY` bookkeeping whether or not any
`DESTROY` existed: its construction inserted its id into the sharded
`live_instance_refcounts` table under a mutex, and its death took a `SeqCst`
swap, a thread-local probe and the same mutex again, only to find that no
`DESTROY` could run. That was about 170 instructions per object death on
`method-call`.

`InstanceAttrs::new` now asks the process-wide "a user `DESTROY` exists" latch
once, at construction (`destroy_applies_at_birth`), and an instance built while
no `DESTROY` exists never touches the table; its death returns on the first
test. This is also rakudo's rule for instances that already exist when a
`DESTROY` is added (an `.^add_method`, an `EVAL`ed class): they never run it,
where mutsu used to run it for them. One case still differs and is recorded as
`docs/rakudo-divergences.md` C13: once some other class has a `DESTROY`, an
instance built before its own class gains one still runs it.

`t/oo/construct/destroy-decided-at-construction.t` pins the `.^add_method`
case before and after the change (in a child process, so no other `DESTROY` is
declared yet), a class declared by `EVAL`, a subclass declared later and
instances built on four threads.
