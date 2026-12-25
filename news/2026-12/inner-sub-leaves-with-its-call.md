# A routine's own sub leaves with the call

A `my sub` in a routine that runs `EVAL`, or that returns a `gather`, stayed registered after the
call and hid an outer sub of the same name for the rest of the program. It leaves with the call
now, and the closures, lazy lists and `EVAL`ed code that outlive the call keep the sub of their own
call (#23864).
