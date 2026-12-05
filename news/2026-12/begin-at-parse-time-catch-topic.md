# A parse-time BEGIN may read its CATCH's exception

`BEGIN { boom(); CATCH { default { @seen.push: .message } } }` waited for the
BEGIN-time prologue. Every `BEGIN` after it waited too (#20166). The analysis
saw the handler's `$_` as a read of the unit's own topic.

A `CATCH` or `CONTROL` handler's topic is the exception it handles, so it is
its own, as a closure's is. Such a `BEGIN` now runs at parse time. A `BEGIN`
that reads the unit's `$_` in its own body still waits for the prologue.
