//! What the compiler asks the evaluator (ADR-22524 D3): the few answers that
//! need the runtime's own operator implementations. `mutsu` installs the table
//! when an interpreter is built; until then (a compiler used on its own) every
//! hook answers "don't know", which only costs a fold.

use crate::value::Value;

/// A binary operator the compiler folds over two constant operands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FoldOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Pow,
    /// `~`, with a zero-denominator Rational operand left unfolded (it dies at
    /// run time, GH #9621).
    Concat,
}

/// The runtime services the compiler calls.
pub struct CompileHooks {
    /// `op` applied to two constants by the VM's own implementation; `None`
    /// when the evaluation raises (the site then stays a run-time op).
    pub fold_binary: fn(FoldOp, Value, Value) -> Option<Value>,
    /// Numeric negation of a constant, as `-` runs it.
    pub fold_negate: fn(Value) -> Option<Value>,
    /// Whether this build runs loop kernels (the `jit` feature), which a
    /// routine's TRIR compile leaves some loops to (ADR-9291 K4).
    pub loop_kernels: fn() -> bool,
}

static HOOKS: std::sync::OnceLock<&'static CompileHooks> = std::sync::OnceLock::new();

/// Install the runtime's answers. The first call wins.
// Cost: O(1).
pub fn install(hooks: &'static CompileHooks) {
    let _ = HOOKS.set(hooks);
}

/// [`CompileHooks::fold_binary`]; `None` before the runtime installed it.
// Cost: what the operator costs on its operands.
pub fn fold_binary(op: FoldOp, l: Value, r: Value) -> Option<Value> {
    HOOKS.get().and_then(|h| (h.fold_binary)(op, l, r))
}

/// [`CompileHooks::loop_kernels`]; `false` before the runtime installed it.
// Cost: O(1).
pub fn loop_kernels() -> bool {
    HOOKS.get().is_some_and(|h| (h.loop_kernels)())
}

/// [`CompileHooks::fold_negate`]; `None` before the runtime installed it.
// Cost: what negation costs on the operand.
pub fn fold_negate(v: Value) -> Option<Value> {
    HOOKS.get().and_then(|h| (h.fold_negate)(v))
}
