# A block calls the subs of the module that wrote it

A block made in one module and called from another called the caller's sub when
both modules declare one of that name: with `sub quote` in both, the
`-> $s { quote($s) }` a module handed out ran the other module's `quote`. The
short call path for blocks that call a sub by name (#23949) left the caller's
package in place. It now runs the block in the package it was written in, as the
general path does (#24034).
