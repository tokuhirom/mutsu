//! TRIR leaves an `nqp::` loop that works a hash with constant keys to the
//! bytecode path, where a loop kernel takes it (ADR-9291 K4, Amendment 2).
//!
//! TRIR runs `nqp::bindkey` / `existskey` / `atkey` through the generic nqp
//! op with boxed operands: about 2,000 instructions per op, a key `String`
//! built per call. The loop kernel runs the same loop with the key's id and
//! one probe per op, about 4.5x faster on the `hashes` part of
//! `benchmarks/bench-nqp-hot-paths.raku` (11 ms against 49 ms for 200,000
//! iterations; rakudo takes about 6 ms). When the kernel declines such a
//! loop at run time, the routine runs on the interpreter, about 1.5x slower
//! than TRIR on that loop: the rule below is kept to the shape the kernel
//! takes, a local receiver and a constant key, and to builds that have loop
//! kernels (`compile_hooks::loop_kernels`).
//!
//! `nqp::create(C)` of a bareword class in an `nqp::` loop goes the same way:
//! TRIR runs it as about 1,000 instructions per iteration (its op loop, the
//! class operand, the create), the loop kernel as a value-slot producer or a
//! scalar-replaced object (ADR-9291 K3, K7) at a fraction of that.

use super::TrirCompiler;
use crate::ast::{Expr, LitView};

/// Whether `e` is a key the loop kernel takes: a `Str` literal, or
/// `nqp::if(c, 'a', 'b')` over two of them.
// Cost: O(1).
fn constant_key(e: &Expr) -> bool {
    let lit = |e: &Expr| matches!(e, Expr::Literal(v) if matches!(v.view(), LitView::Str(_)));
    if lit(e) {
        return true;
    }
    matches!(e, Expr::Call { name, args, .. }
        if name.resolve().as_str() == "nqp::if" && args.len() == 3 && lit(&args[1]) && lit(&args[2]))
}

impl TrirCompiler<'_> {
    /// Decline the routine when the nqp op `op` with `args`, inside an
    /// `nqp::` loop, is a constant-key hash op on a local or a create of a
    /// bareword class (see the module docs). `true` when it declined.
    // Cost: O(1).
    pub(super) fn leaves_hash_loop_to_kernel(&mut self, op: &str, args: &[Expr]) -> bool {
        if self.nqp_loop_depth > 0
            && crate::compile_hooks::loop_kernels()
            && op == "create"
            && matches!(args, [Expr::BareWord(_)])
        {
            self.note_decline(|| {
                "nqp::create of a class in a loop runs as a loop kernel".to_string()
            });
            return true;
        }
        if self.nqp_loop_depth == 0
            || !crate::compile_hooks::loop_kernels()
            || !matches!(op, "bindkey" | "existskey" | "atkey")
            || args.len() < 2
            || !matches!(&args[0], Expr::Var(n) if self.binding_of(n).is_some())
            || !constant_key(&args[1])
        {
            return false;
        }
        let o = op.to_string();
        self.note_decline(|| {
            format!("nqp::{o} with a constant key in a loop runs as a loop kernel")
        });
        true
    }
}
