//! The frameless form of a small pure closure (ADR-22739 S4, leaf inlining).
//!
//! A closure such as `-> $x { sin($x) ** 2 }` that a compiled method body
//! calls through `&!f($x)` or `$f($x)` costs a whole call frame (env, caller
//! frame, signature bind) for a few arithmetic ops. When its body reads
//! nothing but its parameters and constants, and calls nothing but built-in
//! one-argument math routines, the specializing tier runs it as the
//! [`LeafOp`] list kept here instead: no frame, and no effect, so a call that
//! the list cannot finish is simply run again on the ordinary path.
//!
//! The list lives in the closure chunk's JIT state; the interpreter compiles
//! it once per chunk and checks the per-call guards (argument kinds, routine
//! names still built-in) itself.

use crate::opcode::CompoundBaseOp;
use std::sync::OnceLock;
use std::sync::atomic::AtomicU64;

/// One op of a leaf closure: a stack machine over the closure's arguments.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LeafOp {
    /// Push argument `n`.
    Param(u8),
    /// Push constant `n` of the closure chunk.
    Const(u32),
    /// Pop two operands, push their sum, difference, product, quotient or
    /// power.
    Add,
    Sub,
    Mul,
    Div,
    Pow,
    /// An operator of `my int`s, which wraps.
    NativeInt {
        op: CompoundBaseOp,
        unsigned: bool,
    },
    /// Pop one operand, push its negation.
    Negate,
    /// Pop one operand, push the built-in routine named by constant
    /// `name_idx` applied to it (`literal` is the call site's
    /// `literal_native_args`).
    Call1 {
        name_idx: u32,
        literal: u32,
    },
}

/// The most ops a leaf closure may have.
pub const MAX_LEAF_OPS: usize = 32;

/// A closure chunk's leaf form, compiled at most once.
#[derive(Debug, Default)]
pub struct LeafSlot {
    /// `Some(None)`: the chunk has no leaf form.
    pub ops: OnceLock<Option<Box<[LeafOp]>>>,
    /// The routine-table and lexical-import generations under which every
    /// [`LeafOp::Call1`] name was last found to reach its built-in (both 0
    /// until the first check).
    pub gate: [AtomicU64; 2],
    /// The chunk's integer leaf form ([`super::int_leaf`]), which light calls
    /// of subs and closures try first; `Some(None)`: it has none.
    pub int: OnceLock<Option<Box<super::int_leaf::IntLeaf>>>,
    /// Its form for a body that writes captured scalars
    /// ([`super::cell_leaf`]); `Some(None)`: it has none.
    pub cell: OnceLock<Option<Box<super::cell_leaf::CellLeaf>>>,
}
