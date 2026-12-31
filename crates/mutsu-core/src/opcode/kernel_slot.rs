//! A routine's native int kernel state (ADR-19288), carried in its
//! `CompiledCode`'s JIT state. The kernel itself is compiled and entered by
//! `vm::vm_kernel`; this leaf only holds what it leaves behind.

use crate::symbol::Symbol;
use std::sync::atomic::{AtomicBool, AtomicU32};

/// A compiled kernel.
#[derive(Debug, Clone, Copy)]
pub struct KernelInfo {
    /// The native entry point.
    pub entry: usize,
    /// Its parameter count.
    pub arity: u8,
    /// The name every self-call in the body uses; `None` when there is none.
    pub self_name: Option<Symbol>,
    /// The body's value is a comparison result (0 or 1), not an `Int`: only
    /// a predicate (a `.grep` callback) may run such a kernel.
    pub returns_bool: bool,
}

/// One routine's kernel state.
#[derive(Debug, Default)]
pub struct KernelSlot {
    /// Calls seen while cold.
    pub calls: AtomicU32,
    /// `Some(None)`: declined for good. `Some(Some(_))`: compiled.
    pub info: std::sync::OnceLock<Option<KernelInfo>>,
    /// Consecutive entries that bailed.
    pub bail_streak: AtomicU32,
    /// Set after too many consecutive bails: never entered again.
    pub disabled: AtomicBool,
}

/// The machine kind of a loop kernel slot.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotKind {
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
    /// A plain untyped scalar the region only stores the result of an
    /// object-valued nqp op into (ADR-9291 D9, a *value slot*), whatever it
    /// holds. Like `Str`, the value lives in the run's lanes and the exit
    /// (or a bail) stores it through the ordinary store; nothing in the
    /// region reads it. Never an element or declaration kind.
    Val,
}

/// One op of an inlined method call or accessor read (ADR-22416 D4), over
/// a stack of machine `Int`s and `Num`s.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum InlineOp {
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
    /// An `Int` the entry computed from a carried object's class and the
    /// type registry (`nqp::istype`, ADR-9291 K1): each use re-checks the
    /// registry generations it was computed under, and bails otherwise.
    Checked(i64),
}

/// A method call or accessor read on carried objects that a loop kernel
/// computes inline (ADR-22416 D4): the borrowed call shape starting at the
/// receiver's `GetLocal` at `ip` and ending at the `CallMethodMut` at
/// `call_ip`, answered by `ops`, whose result is `result`.
#[derive(Debug, Clone, PartialEq)]
pub struct ObjInline {
    pub ip: u32,
    pub call_ip: u32,
    pub ops: Box<[InlineOp]>,
    pub result: SlotKind,
    /// The `Str` constants `InlineOp::Str` names: the method kernel's own.
    pub strs: Box<[crate::value::Value]>,
}

/// A body-local `my $v = C.new(k => e, ...)` a loop kernel scalar-replaces
/// (ADR-22416 D2): the object lives in one lane per argument, never
/// allocated while the kernel runs.
#[derive(Debug, Clone, PartialEq)]
pub struct ObjVirt {
    /// The `GetBareWord` of the class.
    pub bare_ip: u32,
    /// The `CallMethodMut` of `.new`, whose next op stores into `slot`.
    pub call_ip: u32,
    /// The declared local.
    pub slot: u32,
    /// The instance's layout.
    pub layout: u32,
    /// The layout slot argument `k` is stored into: lane `k`.
    pub attrs: Box<[u32]>,
    /// The class the construction builds.
    pub class: Symbol,
}

/// One op of a call on a virtual receiver (ADR-22539 D3), over a stack of
/// machine `Int`s and `Num`s.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum CallOp {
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
pub enum CallRecv {
    /// A read of the scalar-replaced body local `slot` (ADR-22416 D2).
    Slot(u32),
    /// The virtual temporary the call at this index of
    /// `ObjPrograms::calls` produced.
    Temp(u32),
}

/// A virtual temporary's shape: its class and the layout slot each lane
/// holds, in lane order (ADR-22539 D1).
#[derive(Debug, Clone, PartialEq)]
pub struct TempShape {
    pub class: Symbol,
    pub layout: u32,
    pub attrs: Box<[u32]>,
}

/// A `CallMethod` / `CallMethodMut` on a virtual receiver, computed inline
/// (ADR-22539 D3): the receiver's value is pushed at `recv_ip` and only the
/// call at `call_ip` consumes it, after its `arity` positional arguments.
#[derive(Debug, Clone, PartialEq)]
pub struct ObjCall {
    pub recv_ip: u32,
    pub call_ip: u32,
    pub recv: CallRecv,
    /// Each argument's kind: `true` for a `Num`, `false` for an `Int`.
    pub args: Box<[bool]>,
    pub ops: Box<[CallOp]>,
    /// The temporary the program's `New` builds; `None` for a program whose
    /// value is an `Int` or a `Num`.
    pub temp: Option<TempShape>,
}

/// What a loop kernel computes about objects (ADR-22416): the inlined calls
/// and the scalar-replaced constructions, as the entry resolved them.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct ObjPrograms {
    pub inlines: Box<[ObjInline]>,
    pub virts: Box<[ObjVirt]>,
    /// The calls on virtual receivers (ADR-22539), in region order.
    pub calls: Box<[ObjCall]>,
    /// The native attribute writes on carried objects (ADR-9291 K2), one per
    /// (bind site, receiver slot) the entry could resolve.
    pub writes: Box<[ObjWrite]>,
    /// The `$x := nqp::create(C)` objects the region scalar-replaces
    /// (ADR-9291 K3); each also has its lanes in `virts`.
    pub nqp_virts: Box<[NqpVirt]>,
    /// The carried locals holding an `nqp::hash()` storage that the region's
    /// constant-key `bindkey` / `existskey` / `atkey` act on (ADR-9291 K4,
    /// Amendment 2), in slot order.
    pub hash_slots: Box<[u32]>,
}

/// `$x := nqp::create(C)` at `mark_ip` (its `MarkScalarBindContext`;
/// ADR-9291 K3): an object the loop creates each iteration and only reaches
/// through nqp attribute ops, scalar-replaced. Its lanes are the `virts`
/// entry for `slot`. Lane `k` holds the value the bind at `binds[k]` stores;
/// the exit builds the object with `nqp::create` of `class` and runs those
/// binds on it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NqpVirt {
    pub mark_ip: u32,
    pub slot: u32,
    pub class: Symbol,
    pub binds: Box<[u32]>,
}

/// An `nqp::bindattr_i` / `_n` at `call_ip` on the carried object in local
/// `slot` (ADR-9291 K2): it stores into layout slot `attr` of an instance
/// laid out by `layout`, a `Num` when `num` (else an `Int`). The kernel
/// buffers the value and its iteration's commit writes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ObjWrite {
    pub call_ip: u32,
    pub slot: u32,
    pub layout: u32,
    pub attr: u32,
    pub num: bool,
}

impl ObjPrograms {
    /// Whether the region computes nothing about objects.
    pub fn is_empty(&self) -> bool {
        self.inlines.is_empty()
            && self.virts.is_empty()
            && self.calls.is_empty()
            && self.writes.is_empty()
            && self.nqp_virts.is_empty()
            && self.hash_slots.is_empty()
    }

    /// The `nqp::create` object scalar-replacing local `slot`, if any.
    pub fn nqp_virt_of(&self, slot: u32) -> Option<&NqpVirt> {
        self.nqp_virts.iter().find(|v| v.slot == slot)
    }

    /// The construction scalar-replacing local `slot`, if any.
    pub fn virt_of(&self, slot: u32) -> Option<&ObjVirt> {
        self.virts.iter().find(|v| v.slot == slot)
    }
}

/// A scalar-replaced declaration of a loop body: its `SetVarDynamic` ip, its
/// slot and its lanes' kinds.
pub type VirtDecl = (u32, u32, Box<[SlotKind]>);

/// A free scalar a loop kernel reads: a closure's captured variable (its
/// upvalue index) or a routine-nested sub's (the slot holding its binding).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FreeRead {
    Upvalue(u32),
    LexFree(u32),
}

/// A compiled loop kernel (ADR-19288 D5), specialized to the kinds its carried
/// slots held at entry.
#[derive(Debug)]
pub struct LoopKernelInfo {
    /// The native entry point: `extern "C" fn(*mut LoopCtx, *mut u64) -> u32`.
    pub entry: usize,
    /// The enclosing frame's slots the loop reads and writes, in buffer order
    /// after the counter words.
    pub carried: Box<[(u32, SlotKind)]>,
    /// The body's `my` declarations `(SetVarDynamic ip, slot, kind)`, replayed
    /// with their final values when the kernel finishes the loop.
    pub decls: Box<[(u32, u32, SlotKind)]>,
    /// `CheckReadOnly` / `CheckReadOnlyModify` name operands of the region,
    /// checked once at entry (`true` = the modify form).
    pub readonly_checks: Box<[(bool, u32)]>,
    /// The type constants of the region's declarations and typed carried
    /// slots, and the types of its loops' parameters: the entry checks that
    /// each still names the built-in type (ADR-18034 D1).
    pub type_consts: Box<[u32]>,
    pub param_types: Box<[&'static str]>,
    /// `.Num` call sites `(ip, receiver kind)`, checked at entry to reach
    /// the built-in method.
    pub num_sites: Box<[(u32, SlotKind)]>,
    /// `@a.elems` sites (the `GetLocal` ip), checked at entry to be answered
    /// by the built-in row with the view's length.
    pub elems_sites: Box<[u32]>,
    /// Sub calls `(CallFunc ip, arity)`, each resolved to a sub kernel at
    /// entry; the index is the call's slot in the callee table.
    pub calls: Box<[(u32, u8)]>,
    /// The slot of each array or hash the region reads, in the order the
    /// kernel's code indexes the entry's element views by. The entry declines
    /// a run whose reads arrive in another order.
    pub elem_read_slots: Box<[u32]>,
    /// The region reads a captured array's element (`IndexUpvalue`): the
    /// subscript-dispatch conditions its helper relies on are checked once at
    /// entry (`vm_kernel_upvalue`).
    pub upvalue_index_reads: bool,
    /// The name constants the region stores to by name
    /// (`IndexAssignExprNamed`, a captured array), resolved at entry.
    pub named_stores: Box<[u32]>,
    /// The region's only helper calls that could take a container guard or
    /// run code are its array accesses: a run over one array may keep that
    /// array's guard across iterations (ADR-23783 D4).
    pub quiet: bool,
    /// The `GetLexFree` (scalar) ops of the region: a routine-nested sub's
    /// free-variable reads. The entry fills each one's slot as the op's
    /// first read of a call would (`vm_kernel_upvalue`).
    pub lex_free_sites: Box<[u32]>,
    /// The free scalars the kernel reads inline, in the order its code
    /// indexes the entry's word addresses by (`vm_loop_kernel_free_read`).
    pub free_reads: Box<[FreeRead]>,
    /// The inlined method calls and accessor reads on objects and the
    /// scalar-replaced constructions (ADR-22416), as resolved when the
    /// kernel was compiled. The entry runs the kernel only when resolving
    /// them again gives the same answers.
    pub objs: ObjPrograms,
    /// The body's scalar-replaced declarations `(SetVarDynamic ip, slot,
    /// lane kinds)`, materialized from their lanes when the kernel finishes
    /// the loop; their words follow `decls`' in the buffer.
    pub virt_decls: Box<[VirtDecl]>,
    /// The region has a `~` over `Str` value lanes (ADR-22513): the entry
    /// checks that no user `infix:<~>` or `^find_method` could answer it.
    pub str_concat: bool,
    /// The region has an `eq` / `ne` of `Str` values (ADR-22513 D2): the
    /// entry checks that no user candidate or `^find_method` could answer it.
    pub str_cmp: bool,
    /// The `.chars` calls on `Str` lanes (the call's ip), checked at entry to
    /// reach the built-in method.
    pub str_chars_sites: Box<[u32]>,
}

/// An array local a loop kernel's body reads (`@a[$i]`) or stores into
/// (`@a[$i] = v`) through the kernel element helpers (`vm_kernel_elem`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ElemSlot {
    /// The array's local slot.
    pub slot: u32,
    /// The store's `IndexAssignLocal` name operand (0 for a read-only slot).
    pub name_idx: u32,
    /// Whether the body stores into it; otherwise it only reads it.
    pub store: bool,
    /// Whether the body both reads and stores it (`@a[$i] = @a[$i] + 1`):
    /// its reads go through the stored node, not a view, and its one store
    /// ends the iteration, so a replayed iteration never reads its own
    /// earlier store (`vm_loop_kernel_types::carried_slots`).
    pub live: bool,
    /// Whether it is a `%` hash subscripted by an `Int` key (`%h{$i}`)
    /// rather than an `@` array.
    pub hash: bool,
}

/// A loop site's variant: a code for the kind of each carried slot, followed
/// by a code for the shape and element kind of each read array or hash, and
/// the kernel (`None` when that variant declined).
pub type LoopVariant = (Box<[u8]>, Option<std::sync::Arc<LoopKernelInfo>>);

/// One loop op's kernel state.
#[derive(Debug)]
pub struct LoopSite {
    /// The `ForLoop` / `WhileLoop` op's index.
    pub ip: u32,
    /// Entries seen (the hotness counter).
    pub entries: u32,
    /// Iterations completed in the kernel since its last bail, over all runs
    /// of the loop (ADR-18034 D5).
    pub good: u64,
    /// Entries in a row for whose kinds no kernel could be compiled.
    pub declined: u32,
    /// The iterations the last bail makes the loop wait.
    pub wait: u32,
    /// The starts of the loop still to be turned away.
    pub skip: u32,
    /// The sub calls that reached no sub kernel although the loop was hot:
    /// the kernel bails instead of making them (ADR-18034 D4).
    pub barred: Vec<u32>,
    /// The carried slots of the region, or `None` when the region can never
    /// be a kernel.
    pub carried: Option<std::sync::Arc<[u32]>>,
    /// The array locals the region reads or stores elements of.
    pub elems: std::sync::Arc<[ElemSlot]>,
    /// The receiver `GetLocal` of each borrowed method-call shape in the
    /// region (an inlined call when its receiver holds an object), and the
    /// `CallMethodMut` of each `my $v = C.new(...)` (ADR-22416).
    pub obj_sites: std::sync::Arc<[u32]>,
    /// The locals the region appends to or appends from (`SlotKind::StrLen`
    /// when they hold a `Str`), and the locals it assigns with `=`
    /// (ADR-22513).
    pub str_appended: std::sync::Arc<[u32]>,
    pub str_assigned: std::sync::Arc<[u32]>,
    /// The locals the region only stores an object-valued nqp op's result
    /// into (ADR-9291 D9): value slots when the entry admits them.
    pub val_slots: std::sync::Arc<[u32]>,
    /// The names of the code's locals and upvalues: no kernel runs while the value of one
    /// of them may live outside its slot.
    pub names: crate::local_read_names::NameMask,
    /// Compiled (or declined) variants, keyed by the carried slots' kinds.
    pub variants: Vec<LoopVariant>,
}

/// Every loop site of one `CompiledCode`.
#[derive(Debug, Default)]
pub struct LoopKernelTable {
    pub sites: std::sync::Mutex<Vec<LoopSite>>,
    /// The loops that are no kernels, as far as their entries tell, by the low
    /// bits of their op index: one that starts asks this before it takes the
    /// lock. A bit two loops share is never set.
    settled: std::sync::atomic::AtomicU64,
}

impl LoopKernelTable {
    /// Whether the loop at `ip` was found to be no kernel. A loop may become
    /// one when its variables hold other kinds, so it is asked again now and
    /// then.
    // Cost: O(1), no lock.
    #[inline]
    pub fn is_settled(&self, ip: u32) -> bool {
        self.settled.load(std::sync::atomic::Ordering::Relaxed) >> (ip % 64) & 1 != 0
    }

    /// Records whether the loop at `ip`, one of `sites`, is no kernel.
    // Cost: O(s), s = loop sites.
    pub fn settle(&self, sites: &[LoopSite], ip: u32, no_kernel: bool) {
        use std::sync::atomic::Ordering::Relaxed;
        let bit = 1u64 << (ip % 64);
        let alone = sites.iter().filter(|s| s.ip % 64 == ip % 64).count() == 1;
        if no_kernel && alone {
            self.settled.fetch_or(bit, Relaxed);
        } else if self.settled.load(Relaxed) & bit != 0 {
            self.settled.fetch_and(!bit, Relaxed);
        }
    }

    /// Whether a kernel of these loops has run and is not waiting after a
    /// bail.
    // Cost: O(s), s = loop sites; one lock.
    pub fn any_ran(&self) -> bool {
        self.sites
            .lock()
            .is_ok_and(|sites| sites.iter().any(|site| site.good > 0 && site.wait == 0))
    }
}
