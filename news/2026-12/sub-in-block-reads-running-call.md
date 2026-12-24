# A sub declared in a block reads the variables of the running call

When a block is called through a `&` parameter, a `my sub` inside it kept
reading the `my` variables of the first call. It now reads those of the call
that is running (#23606).
