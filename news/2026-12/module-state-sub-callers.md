# A module's routine has one `state` for all its callers

A `state` variable of a routine exported by a module existed twice: once for
calls from the program and once for calls from the module's own classes, for
example from the default of an attribute. Both now use the same variable.
`Getopt::Long` compares such stored converters and refused valid signatures.
