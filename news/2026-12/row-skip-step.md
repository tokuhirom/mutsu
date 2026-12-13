# Skipping the built-in rows is one named step

Whether a method call bypasses the method table's built-in rows (a shadowing
declaration of the program, `.VAR`, a rw callback such as `@a.map({ $_++ })`
that must write back into the named array, a `role R is Hash` pun whose role
declares the method, `.keys` on a hash with a declared key type, a
carried-state owner) was decided inline in each of the VM's two call-method
ops, with method names tested there. It now lives in `src/vm/vm_row_skip.rs`
(ADR-21132 D5): the ops call `call_skips_rows` / `mut_call_skips_rows`. No
behaviour changes.

Part of #11276 and #21132 (D6 condition 2).
