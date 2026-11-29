# The JIT fast tier no longer runs a borrowed method call twice

The JIT's fast compile tier batches runs of straight-line ops into one
`step_run` call. The receiver `GetLocal` of a borrowable method call
(ADR-19599) is not straight-line, though: its interpreter arm can run the whole
call and continue after it. When such a `GetLocal` ended a batched run, the call
ran inside the run and then again from the emitted code, on its own result, so
`$obj.id` in a large enough loop body died with `No such method 'id' for
invocant of type 'Int'`. A batched run now stops before that `GetLocal`, which
keeps the speed tier's emission and its skip past the call. App::Moneymoor's
budget-rollover, invariants and target-derivation suites, EEL's window anchors and Timezones::ZoneInfo's round trip pass again (#19671, #19673, #19674).
