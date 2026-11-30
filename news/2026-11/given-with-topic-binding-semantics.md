`given` and `with` topics now honor read-only source bindings. Rebinding `$_` leaves the original source unchanged, and destructive `tr///` writes through a writable topic to its source.
