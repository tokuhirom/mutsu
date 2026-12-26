# A `my sub` nobody calls early is registered once per call of its routine

A `my sub` in a routine body was registered twice on every call: at the body's
entry, so that a statement above it can call it, and where it is declared. When
the compiler sees that nothing above the declaration can run it, the first
registration is gone. (Refs #23855)
