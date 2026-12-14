# Reading `MY::<$x>` no longer builds the whole pad

A `MY::<$x>` read with a literal key built the full pad: every lexical in
scope, plus a scan of the environment for package names, imports and
routines. When the scope declares the key, the read now builds only that
entry. With 800 variables in scope, a read costs about 7.5K instructions,
down from 28K. A key the scope does not declare, and every other
pseudo-package, take the same path as before.
