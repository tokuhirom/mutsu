# Numeric method kernels run on a stack of plain numbers

A method kernel (ADR-19537 D3) evaluates on a small value stack. Every slot
there is a `KV`, which may hold a `Str` value, so each push and the final
stack drop paid that value's drop glue, and `.sqrt` built a `Value`, asked the
shared `sqrt_numeric` and unpacked the answer again.

A kernel with no string constant, no `~` and a numeric last op
(`method distance-to(Point $other) { (($!x - $other.x) ** 2 + ...).sqrt }`)
now runs on a stack of `Num` slots (`src/vm/vm_method_kernel_num.rs`), a
`Copy` type. In such a kernel every value a read pushes is an operand of
`+ - *`, `** k` or `.sqrt`, all of which bail on a `Str`. So a `Str` read bails
at the read rather than a few ops later, and nothing in between has an
effect. Both lanes share one implementation of each operator (`num_arith`,
`num_pow_const`, `num_sqrt`), and `.sqrt` of an `Int` or `Num` everywhere goes
through `arith::sqrt_real`.

Callgrind per warm workload: method-call 84.13M → 83.81M Ir (−0.38%).
bench-class (string kernels) and poly-call are unchanged. Most of what is
left of a numeric kernel call is in its reads: about 150 Ir per attribute or
accessor read, spent on the attribute map's read lock, the instance view and
the pristine-bit clear.
