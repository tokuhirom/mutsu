//! A routine's native int kernel state (ADR-19288), carried in its
//! `CompiledCode`'s JIT state. The kernel itself is compiled and entered by
//! `vm::vm_kernel`; this leaf only holds what it leaves behind.

use crate::symbol::Symbol;
use std::sync::atomic::{AtomicBool, AtomicU32};

/// A compiled kernel.
#[derive(Debug, Clone, Copy)]
pub(crate) struct KernelInfo {
    /// The native entry point.
    pub(crate) entry: usize,
    /// Its parameter count.
    pub(crate) arity: u8,
    /// The name every self-call in the body uses; `None` when there is none.
    pub(crate) self_name: Option<Symbol>,
    /// The body's value is a comparison result (0 or 1), not an `Int`: only
    /// a predicate (a `.grep` callback) may run such a kernel.
    pub(crate) returns_bool: bool,
}

/// One routine's kernel state.
#[derive(Debug, Default)]
pub(crate) struct KernelSlot {
    /// Calls seen while cold.
    pub(crate) calls: AtomicU32,
    /// `Some(None)`: declined for good. `Some(Some(_))`: compiled.
    pub(crate) info: std::sync::OnceLock<Option<KernelInfo>>,
    /// Consecutive entries that bailed.
    pub(crate) bail_streak: AtomicU32,
    /// Set after too many consecutive bails: never entered again.
    pub(crate) disabled: AtomicBool,
}

/// The machine kind of a loop kernel slot.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SlotKind {
    /// A plain `Int` held as an `i64`.
    Int,
    /// A `Num` held as an `f64`.
    Num,
    /// A plain `Str` the region only appends to (`$s ~= "lit"`), held by its
    /// local slot as ever; the kernel's word is the buffer's byte length,
    /// which a bail restores by truncating to it (ADR-19681). Never an
    /// element kind.
    StrLen,
}

/// A compiled loop kernel (ADR-19288 D5), specialized to the kinds its carried
/// slots held at entry.
#[derive(Debug)]
pub(crate) struct LoopKernelInfo {
    /// The native entry point: `extern "C" fn(*mut LoopCtx, *mut u64) -> u32`.
    pub(crate) entry: usize,
    /// The enclosing frame's slots the loop reads and writes, in buffer order
    /// after the counter words.
    pub(crate) carried: Box<[(u32, SlotKind)]>,
    /// The body's `my` declarations `(SetVarDynamic ip, slot, kind)`, replayed
    /// with their final values when the kernel finishes the loop.
    pub(crate) decls: Box<[(u32, u32, SlotKind)]>,
    /// `CheckReadOnly` / `CheckReadOnlyModify` name operands of the region,
    /// checked once at entry (`true` = the modify form).
    pub(crate) readonly_checks: Box<[(bool, u32)]>,
    /// `.Num` call sites `(ip, receiver kind)`, checked at entry to reach
    /// the built-in method.
    pub(crate) num_sites: Box<[(u32, SlotKind)]>,
    /// Sub calls `(CallFunc ip, arity)`, each resolved to a sub kernel at
    /// entry; the index is the call's slot in the callee table.
    pub(crate) calls: Box<[(u32, u8)]>,
    /// The region stores under a `"prefix$i"` key, whose text the store
    /// helper builds as the built-in interpolation would.
    pub(crate) str_keys: bool,
    /// The slot of each array or hash the region reads, in the order the
    /// kernel's code indexes the entry's element views by. The entry declines
    /// a run whose reads arrive in another order.
    pub(crate) elem_read_slots: Box<[u32]>,
    /// The region reads a captured array's element (`IndexUpvalue`): the
    /// subscript-dispatch conditions its helper relies on are checked once at
    /// entry (`vm_kernel_upvalue`).
    pub(crate) upvalue_index_reads: bool,
    /// The `GetLexFree` (scalar) ops of the region: a routine-nested sub's
    /// free-variable reads. The entry fills each one's slot as the op's
    /// first read of a call would (`vm_kernel_upvalue`).
    pub(crate) lex_free_sites: Box<[u32]>,
}

/// An array local a loop kernel's body reads (`@a[$i]`) or stores into
/// (`@a[$i] = v`) through the kernel element helpers (`vm_kernel_elem`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ElemSlot {
    /// The array's local slot.
    pub(crate) slot: u32,
    /// The store's `IndexAssignLocal` name operand (0 for a read-only slot).
    pub(crate) name_idx: u32,
    /// Whether the body stores into it; otherwise it only reads it. A slot is
    /// never both: a replayed iteration must not read its own earlier store.
    pub(crate) store: bool,
    /// Whether it is a `%` hash subscripted by an `Int` key (`%h{$i}`)
    /// rather than an `@` array.
    pub(crate) hash: bool,
}

/// A loop site's variant: a code for the kind of each carried slot, followed
/// by a code for the shape and element kind of each read array or hash, and
/// the kernel (`None` when that variant declined).
pub(crate) type LoopVariant = (Box<[u8]>, Option<std::sync::Arc<LoopKernelInfo>>);

/// One loop op's kernel state.
#[derive(Debug)]
pub(crate) struct LoopSite {
    /// The `ForLoop` / `WhileLoop` op's index.
    pub(crate) ip: u32,
    /// Entries seen (the hotness counter).
    pub(crate) entries: u32,
    /// The carried slots of the region, or `None` when the region can never
    /// be a kernel.
    pub(crate) carried: Option<std::sync::Arc<[u32]>>,
    /// The array locals the region reads or stores elements of.
    pub(crate) elems: std::sync::Arc<[ElemSlot]>,
    /// Compiled (or declined) variants, keyed by the carried slots' kinds.
    pub(crate) variants: Vec<LoopVariant>,
}

/// Every loop site of one `CompiledCode`.
#[derive(Debug, Default)]
pub(crate) struct LoopKernelTable {
    pub(crate) sites: std::sync::Mutex<Vec<LoopSite>>,
}
