# A Hash or Array built from a returned parameter is writable

A routine that returns its read-only parameter (`sub id($v) { $v }`) hands
back the parameter's container, as on rakudo. The Hash and Array
copy-constructors (`{a => id("w")}`, `%(...)`, `[...]`, `List.Hash`,
`Seq.Hash`, `hash(...)`) kept that read-only container as the new element's
container, so a later `$h<a> = 1` died with "Cannot assign to an immutable
value". The bug only showed when some `&` variable existed elsewhere in the
compilation unit, which changed how the parameter was returned.

These constructors now store the value, not the read-only cell, through
`Value::without_readonly_cell`. MCP::Client's recursive policy copy (#21444)
works again.
