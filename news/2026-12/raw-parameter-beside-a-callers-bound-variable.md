# A raw parameter takes the routine's own `$z`, not a caller's read-only one

- A routine that closes over the file's `$z` can pass it to an `is raw` or
  sigilless parameter while a caller has bound its own `$z` with `:=`.
  - In a program with a symbolic lookup such as `CALLER::MY::('\z')`, the
    parameter was read-only, and a write to it died with "Cannot modify an
    immutable Int". It happened when the called routine also has a slurpy or a
    named parameter with a default.
  - `t/vm/binding/callee-beside-a-callers-bound-variable.t` failed for the same
    reason with `MUTSU_CALL_FRAME=full`, the setting of the nightly `call-frames`
    job.
