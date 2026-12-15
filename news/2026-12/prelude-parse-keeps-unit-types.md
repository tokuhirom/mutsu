# A module's second run no longer compiles it again

The first load of a builtin prelude (parsed lazily, on the first unit that
needs one) reset the parser's scopes between a module's parse and its compile.
The compile then missed the module's own type names, and the next run, which
saw them, found a recorded input changed and compiled the module a second time
(`NativeCall::Types`, `Hash::Merge` and others; only the third run was served
from the cache). A prelude's parse now leaves the parser state as it found it
(#22317).
