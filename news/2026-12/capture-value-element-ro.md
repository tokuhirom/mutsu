Assigning to a positional or named Capture element now throws
`X::Assignment::RO` when the captured argument is a bare value. A Capture
element backed by the caller's variable continues to write through to it.
