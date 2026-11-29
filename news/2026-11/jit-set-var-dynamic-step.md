# A `my` declaration in a JIT loop body skips the interpreter dispatch

A loop body that declares lexicals (`my $dog = Dog.new(...)`) runs a
`SetVarDynamic` op for every declaration on every iteration. The JIT compiled
the body, but ran this op through the generic `step` shim: an `exec_one` call,
its dispatch prologue and the opcode-group match.

The op cannot fail, so `vm_jit_set_var_dynamic_step::set_var_dynamic_step`
calls its body, `exec_set_var_dynamic_op`, directly. The interpreter arm
runs the same body, and so does the loop kernel. A `DESTROY` that exits while
the previous value is released is reported as `step` reports it. This is
part of the `bench-class` work in #19293.
