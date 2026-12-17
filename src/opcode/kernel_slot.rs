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
    /// A plain `Rat` whose parts fit an `i64`, held as an `i128`: the
    /// numerator in the low half, the denominator (positive, in lowest
    /// terms) in the high half (ADR-22521 D1). Two buffer words.
    Rat,
    /// A plain `Str` the region only appends to (`$s ~= "lit"`), held by its
    /// local slot as ever; the kernel's word is the buffer's byte length,
    /// which a bail restores by truncating to it (ADR-19681). Never an
    /// element kind.
    StrLen,
    /// A plain instance the region never writes, read only as the receiver
    /// or argument of an inlined method call or accessor read (ADR-22416
    /// D1, a *carried* object). The kernel holds no word for it: each read
    /// of an attribute goes through a helper on the slot itself. Never an
    /// element or declaration kind.
    Obj,
    /// A plain `Str` the region reads or assigns with `=` (ADR-22513 D1, a
    /// *`Str` value slot*). The kernel's word is unused: the value lives in
    /// the run's `Str` lanes, and the exit stores the final one through the
    /// ordinary store. Never an element or declaration kind.
    Str,
}

/// One op of an inlined method call or accessor read (ADR-22416 D4), over
/// a stack of machine `Int`s and `Num`s.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum InlineOp {
    Int(i64),
    Num(f64),
    /// The layout slot `attr` of the carried object in local `slot`, whose
    /// layout must be `layout`: a body's `$!x` read, or a generated
    /// accessor's lane slot. `num` says it is a `Num` (else an `Int`). Any
    /// other value bails.
    Read {
        slot: u32,
        layout: u32,
        attr: u32,
        num: bool,
    },
    Add,
    Sub,
    Mul,
    /// `** k` on an `Int`.
    Pow(u32),
    Sqrt,
    Negate,
    /// The layout slot `attr` of the carried object in local `slot`, whose
    /// layout must be `layout`, holding a plain `Str` (ADR-22513 D3): read
    /// into a `Str` lane. Any other value bails.
    ReadStr {
        slot: u32,
        layout: u32,
        attr: u32,
    },
    /// The program's `Str` constant at this index (`ObjInline::strs`).
    Str(u32),
    /// `~` of the two values on top, each a `Str` or an `Int`, into a `Str`
    /// lane (ADR-22513 D3).
    Concat,
}

/// A method call or accessor read on carried objects that a loop kernel
/// computes inline (ADR-22416 D4): the borrowed call shape starting at the
/// receiver's `GetLocal` at `ip` and ending at the `CallMethodMut` at
/// `call_ip`, answered by `ops`, whose result is `result`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ObjInline {
    pub(crate) ip: u32,
    pub(crate) call_ip: u32,
    pub(crate) ops: Box<[InlineOp]>,
    pub(crate) result: SlotKind,
    /// The `Str` constants `InlineOp::Str` names: the method kernel's own.
    pub(crate) strs: Box<[crate::value::Value]>,
}

/// A body-local `my $v = C.new(k => e, ...)` a loop kernel scalar-replaces
/// (ADR-22416 D2): the object lives in one lane per argument, never
/// allocated while the kernel runs.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ObjVirt {
    /// The `GetBareWord` of the class.
    pub(crate) bare_ip: u32,
    /// The `CallMethodMut` of `.new`, whose next op stores into `slot`.
    pub(crate) call_ip: u32,
    /// The declared local.
    pub(crate) slot: u32,
    /// The instance's layout.
    pub(crate) layout: u32,
    /// The layout slot argument `k` is stored into: lane `k`.
    pub(crate) attrs: Box<[u32]>,
    /// The class the construction builds.
    pub(crate) class: Symbol,
}

/// One op of a call on a virtual receiver (ADR-22539 D3), over a stack of
/// machine `Int`s and `Num`s.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum CallOp {
    Int(i64),
    Num(f64),
    /// The receiver's lane holding layout slot `attr`.
    SelfAttr(u32),
    /// The positional argument at this index.
    Arg(u8),
    Add,
    Sub,
    Mul,
    /// `** k` on an `Int`.
    Pow(u32),
    Sqrt,
    Negate,
    /// The construction ending the program (ADR-22539 D1): the top values,
    /// one per lane of the call's `temp`, become a virtual temporary.
    New,
}

/// Where a call's virtual receiver comes from (ADR-22539 D3).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CallRecv {
    /// A read of the scalar-replaced body local `slot` (ADR-22416 D2).
    Slot(u32),
    /// The virtual temporary the call at this index of
    /// `ObjPrograms::calls` produced.
    Temp(u32),
}

/// A virtual temporary's shape: its class and the layout slot each lane
/// holds, in lane order (ADR-22539 D1).
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct TempShape {
    pub(crate) class: Symbol,
    pub(crate) layout: u32,
    pub(crate) attrs: Box<[u32]>,
}

/// A `CallMethod` / `CallMethodMut` on a virtual receiver, computed inline
/// (ADR-22539 D3): the receiver's value is pushed at `recv_ip` and only the
/// call at `call_ip` consumes it, after its `arity` positional arguments.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ObjCall {
    pub(crate) recv_ip: u32,
    pub(crate) call_ip: u32,
    pub(crate) recv: CallRecv,
    /// Each argument's kind: `true` for a `Num`, `false` for an `Int`.
    pub(crate) args: Box<[bool]>,
    pub(crate) ops: Box<[CallOp]>,
    /// The temporary the program's `New` builds; `None` for a program whose
    /// value is an `Int` or a `Num`.
    pub(crate) temp: Option<TempShape>,
}

/// What a loop kernel computes about objects (ADR-22416): the inlined calls
/// and the scalar-replaced constructions, as the entry resolved them.
#[derive(Debug, Clone, PartialEq, Default)]
pub(crate) struct ObjPrograms {
    pub(crate) inlines: Box<[ObjInline]>,
    pub(crate) virts: Box<[ObjVirt]>,
    /// The calls on virtual receivers (ADR-22539), in region order.
    pub(crate) calls: Box<[ObjCall]>,
}

impl ObjPrograms {
    /// Whether the region computes nothing about objects.
    pub(crate) fn is_empty(&self) -> bool {
        self.inlines.is_empty() && self.virts.is_empty() && self.calls.is_empty()
    }

    /// The construction scalar-replacing local `slot`, if any.
    pub(crate) fn virt_of(&self, slot: u32) -> Option<&ObjVirt> {
        self.virts.iter().find(|v| v.slot == slot)
    }
}

/// A scalar-replaced declaration of a loop body: its `SetVarDynamic` ip, its
/// slot and its lanes' kinds.
pub(crate) type VirtDecl = (u32, u32, Box<[SlotKind]>);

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
    /// `@a.elems` sites (the `GetLocal` ip), checked at entry to be answered
    /// by the built-in row with the view's length.
    pub(crate) elems_sites: Box<[u32]>,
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
    /// The inlined method calls and accessor reads on objects and the
    /// scalar-replaced constructions (ADR-22416), as resolved when the
    /// kernel was compiled. The entry runs the kernel only when resolving
    /// them again gives the same answers.
    pub(crate) objs: ObjPrograms,
    /// The body's scalar-replaced declarations `(SetVarDynamic ip, slot,
    /// lane kinds)`, materialized from their lanes when the kernel finishes
    /// the loop; their words follow `decls`' in the buffer.
    pub(crate) virt_decls: Box<[VirtDecl]>,
    /// The region has a `~` over `Str` value lanes (ADR-22513): the entry
    /// checks that no user `infix:<~>` or `^find_method` could answer it.
    pub(crate) str_concat: bool,
    /// The region has an `eq` / `ne` of `Str` values (ADR-22513 D2): the
    /// entry checks that no user candidate or `^find_method` could answer it.
    pub(crate) str_cmp: bool,
    /// The `.chars` calls on `Str` lanes (the call's ip), checked at entry to
    /// reach the built-in method.
    pub(crate) str_chars_sites: Box<[u32]>,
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
    /// The receiver `GetLocal` of each borrowed method-call shape in the
    /// region (an inlined call when its receiver holds an object), and the
    /// `CallMethodMut` of each `my $v = C.new(...)` (ADR-22416).
    pub(crate) obj_sites: std::sync::Arc<[u32]>,
    /// The locals the region appends to or appends from (`SlotKind::StrLen`
    /// when they hold a `Str`), and the locals it assigns with `=`
    /// (ADR-22513).
    pub(crate) str_appended: std::sync::Arc<[u32]>,
    pub(crate) str_assigned: std::sync::Arc<[u32]>,
    /// Compiled (or declined) variants, keyed by the carried slots' kinds.
    pub(crate) variants: Vec<LoopVariant>,
}

/// Every loop site of one `CompiledCode`.
#[derive(Debug, Default)]
pub(crate) struct LoopKernelTable {
    pub(crate) sites: std::sync::Mutex<Vec<LoopSite>>,
}
