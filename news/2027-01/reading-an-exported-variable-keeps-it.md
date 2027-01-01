# An imported variable keeps its value after the first output

With `our $v is export = 1` in a `unit module`, `say $v; say $v` printed `1` and `(Any)`, and
the importer no longer saw what the module wrote to `$v`. The import had noted that `$v` was to
be taken from the environment, and the first call after the import did that although the
declaration had bound the variable in the meantime.
