# An instruction that looks a name up says why

`GetGlobal`, `SetGlobal`, `GetBareWord` and their variants look a name up while the program runs.
Each of them now carries a `ByNameReason`: a dynamic variable, a pseudo-package, or one of the gaps
that keep the compiler from settling the name. Only `compiler/resolve.rs` builds these instructions,
and `make check-by-name-ops` refuses any other site. Nothing changes for a running program; the
reasons are the work list for resolving names once, at compile time (ADR-23781, step 1).
