# A refused call's backtrace starts in the routine called

The backtrace of a call whose arguments do not bind now has the frame of the
routine called for an anonymous `sub` or `method` too, and for an unexpected
named argument on every call path. Before, it started at the caller.

`Backtrace::Frame` has `.subtype`, which answers `sub`, `method`, `block` and so on.

Unwrapping a routine with a handle that is not its own says
"Cannot unwrap routine: invalid wrap handle", as Rakudo does.
