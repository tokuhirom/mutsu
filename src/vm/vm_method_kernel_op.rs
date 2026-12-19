//! The op list a method kernel runs (`vm_method_kernel`): one entry per
//! value-stack operation the kernel's compilation admits.

use super::*;

/// One kernel op over the value stack.
#[derive(Debug, Clone, Copy)]
pub(super) enum KOp {
    Int(i64),
    Num(f64),
    /// The kernel's string constant at this index.
    Str(u16),
    /// The positional argument at this index (the invocant not counted).
    Param(u16),
    /// The receiver's scalar attribute behind local slot `idx` of the body.
    Attr(u32),
    /// The generated accessor `name` of the positional argument at this
    /// index (`$other.x`); the last field indexes the kernel's
    /// accessor-slot memo.
    ParamAccessor(u16, Symbol, u16),
    /// The zero-argument method `name` of the receiver (`$.x`, `self.x`,
    /// `self.describe()`): its generated accessor when the accessor lane
    /// holds one, otherwise the kernel of the leaf method its plan holds. The
    /// last field indexes the kernel's accessor-slot memo.
    SelfMethod(Symbol, u16),
    /// The generated accessor `name` of the receiver's scalar attribute behind
    /// local slot `idx` (`$!right.rank`); the last field indexes the
    /// kernel's accessor-slot memo. A pure read, as `ParamAccessor` is.
    AttrAccessor(u32, Symbol, u16),
    /// `.elems` of the receiver's `@`/`%` attribute behind local slot `idx`
    /// (`@!a.elems`, `%!h.elems`): the count of a reified Array or a Hash,
    /// read in place (`Interpreter::kernel_attr_elems`).
    AttrElems(u32),
    /// Pop the top value as the new value of the receiver's scalar attribute
    /// behind local slot `idx` (`$!rank = e`). Only a construction phase
    /// step's kernel has one (ADR-22710 D2): the store is buffered, and the
    /// whole buffer is committed only once the body has finished
    /// (`vm_phase_step_kernel`), so a bail still leaves the object as it was.
    AttrStore(u32),
    /// `max(a, b)` (`true`) or `min(a, b)` of two numbers of one type, when
    /// the name reaches the core routine (`kernel_core_minmax_ok`). Only a
    /// phase step's kernel has one (ADR-22710 D2).
    MaxMin(bool),
    /// The receiver itself (`self` not followed by a call): a plain object,
    /// which only a kernel whose result it is can use.
    SelfValue,
    Add,
    Sub,
    Mul,
    /// `** k`, `k` a constant pushed just before (folded in here).
    PowConst(i64),
    Sqrt,
    /// `~` of the top `n` values in order (`n >= 2`): a left-associated
    /// chain `a ~ b ~ c` fused into one join (`fuse_concats`).
    ConcatN(u8),
    /// Prefix `-`.
    Negate,
    /// A numeric comparison (`== != < <= > >=`).
    NumCmp(super::vm_method_kernel_value::NumCmp),
    /// `eq` (`false`) or `ne` (`true`).
    StrEq(bool),
    /// Prefix `!` / `not`: the negated truth.
    Not,
    /// `.defined`.
    Defined,
    /// Push a copy of the top value (the kept left operand of `&&`).
    Dup,
    /// Drop the top value.
    Pop,
    /// Pop the top value; continue at kernel op `t` when it is false.
    JumpIfFalse(u16),
    /// Continue at kernel op `t` when the top value is true, keeping it
    /// (the `||` result).
    JumpIfTrue(u16),
    /// Continue at kernel op `t`.
    Jump(u16),
    /// Build the object of the kernel's construction at this index from the
    /// top `n` values, its named arguments (`vm_method_kernel_ctor`).
    New(u16, u8),
    /// Push `Nil`.
    Nil,
    /// Return the top value (a `return` before the body's end).
    Ret,
    /// Give the call back to the frame: the body goes on past what the
    /// kernel compiled (a guard kernel's end).
    Bail,
}

impl super::vm_method_kernel::MethodKernel {
    /// The kernel reads the count of an `@`/`%` attribute (`KOp::AttrElems`).
    // Cost: O(n), n = ops, once per plan.
    pub(crate) fn reads_attr_aggregates(&self) -> bool {
        self.ops.iter().any(|k| matches!(k, KOp::AttrElems(_)))
    }
}
