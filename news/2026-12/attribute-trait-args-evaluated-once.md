# An attribute's `is default(...)` runs once

An `is default(...)` argument without an `= value` initializer was evaluated again for every `.new`, so a side effect repeated and each instance got a fresh object (`is default([])`); it is now evaluated once, when the class is composed, and every instance starts with that value, as in rakudo. In `EVAL`, the forward declaration of a class no longer evaluates `is default(...)` and `is required(...)` arguments before the statements ahead of the class have run, which printed a spurious uninitialized-value warning.
