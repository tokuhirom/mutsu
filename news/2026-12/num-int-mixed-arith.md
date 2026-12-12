# A fast path for Num/Int mixed `+`, `-` and `*`

The arithmetic opcodes answered `Int op Int` and `Num op Num` inline, but a
mixed pair (`$num + $int`, `$int * $num`) went through the junction and
numeric-bridge wrapper, about 2,600 instructions per operation. They now widen
the `Int` exactly as `arith_add` / `arith_sub` / `arith_mul` do and answer in
`Num`. Division keeps the general path, since a `Num` divided by zero must
still raise.

On a loop shaped like Math::SparseMatrix's CSR dot product
(`self.values[$i] * $B.values[$i] + self.col-index[$i]`, run in a method
body), instructions fell from 3.04G to 2.08G. The user-operator candidate
helpers moved out of `vm_arith_ops.rs` into `vm_user_infix_candidates.rs`.
