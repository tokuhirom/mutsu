# Internal calls on built-in instances use their method rows

An internal call on a built-in `Instance` could reach the compiled method
resolver without passing through the `CallMethod` opcode's native-row probe.
The resolver recognized the method as native and sent it to the by-name
interpreter carrier. It now resolves a row for the receiver and positional
arity, then calls the shared native dispatcher. Methods without an applicable
row retain their existing class dispatch. User methods still take priority.

For example, comparing an `IO::Handle`'s `.path` with an `IO::Path` in `Test.is`
now resolves the path's `Str` method through its row instead of the by-name
carrier. This is one slice of #20195; the instance fork remains for native
methods whose rows do not yet answer the call.
