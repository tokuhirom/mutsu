`for` now binds the element containers of an Array returned through a sigilless
parameter's `.list`, even when the source has no variable name. A Hash iteration
pair also passes its live value reference to a routine that requests a writable
argument. Ordinary reads of `Pair.value` still return the value.
