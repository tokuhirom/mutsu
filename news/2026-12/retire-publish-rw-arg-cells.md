# The rw-argument cell publish before a call is retired

This is ADR-19693 stage 3c (#19693). Before a call reached the general binder,
`publish_rw_arg_cells` and its method twin `publish_rw_arg_cells_by_source`
copied the caller's shared cell into the caller's `Env`. The binder could then
find it by name. This happened for each `is rw` / `is raw` argument whose
caller slot already held a cell (#12907, #16377).

Stages 3a to 3c removed the need for that copy. The binder now finds the
caller's slot through the call-frame record and binds that cell directly. It
also binds the shared cell of a captured or free variable from the env tier
the variable already lives in. With the publish disabled, every `t/` category
and the whitelisted roast suite still pass. So the six call sites and both
functions are removed, and a call no longer writes the caller's env on the
way in.

One case still needed the publish. A sigilless `\c` parameter can relay its
caller's variable to a routine that the general binder serves; in
`sub outer(\c) { inner(c) }` the outer frame binds `\c` on a light path. That
slot already holds the caller's cell. A sigilless term owns no Scalar of its
own, so the binder never promotes it. It now binds the term's slot when the
slot already holds a shared cell.
