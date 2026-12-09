# `IO::Spec.select`

`IO::Spec.select($os)` now answers the `IO::Spec` class for an OS name, as
rakudo's table spells it and case-insensitively: the DOS family (`MSWin32`,
`os2`, `dos`, `symbian`, `NetWare`, `Win32`) is `IO::Spec::Win32`, `cygwin` is
`IO::Spec::Cygwin`, `qnx`/`nto` is `IO::Spec::QNX`, and every other name is
`IO::Spec::Unix`. Without a token it is `$*SPEC`'s class. Every class of the
family inherits it.

The `IO::Spec` base class gets its own method-table dispatch shape, which
reaches only the `select` row. Alma's `Alma::Test` calls
`IO::Spec.select().tmpdir()` at load time, so every Alma test file died on it.
