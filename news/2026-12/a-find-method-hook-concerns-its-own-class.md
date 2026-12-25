# A `^find_method` hook concerns its own class

A class with its own `method ^find_method` used to take the method calls of
every class off the compiled paths: accessors up to 38 times slower, method
calls 4 to 9 times. Each call now asks whether its receiver's class has the
hook (ADR-23783 D1). In the same way an array changed through `cas` or by
several threads no longer slows the reads of the others, and a wrapped or
role-mixed routine no longer slows the calls of other imported multis and
short closures.

`make checks` now refuses a process-wide flag that switches a fast path off,
unless a comment says why no single object can be asked instead
(`scripts/check-process-flags.py`).
