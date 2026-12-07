# Parked tasks complete under a limited address space in debug builds

Three thousand `start` tasks could park on one Promise under a 1.5 GB address-space limit, but
resolving it made the worker pool grow until its stack reservations left no room for the task
contexts. The next small allocation aborted the debug process (#20383).

Optional pool growth now uses half the general stack budget. Required threads and stack segments
keep their existing budget, so a blocked worker can still make progress and deep calls can still
grow. The existing 3,000-task regression test covers the complete park and resume cycle.
