//! Loop kernels: the kinds of the typing pass's abstract stack entries
//! (ADR-19288 D5), split out of `vm_loop_kernel_types`.

use crate::opcode::kernel_slot::SlotKind;

/// The kind of an abstract stack entry.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum K {
    Int,
    Num,
    /// A small `Rat` (ADR-22521): an `i128` of numerator (low) and
    /// denominator (high).
    Rat,
    Bool,
    /// An array or hash local about to be subscripted (`@a` before `[$i]`):
    /// only an `Index` consumes it.
    Arr(u32),
    /// A grid's row index already applied (`@g[$i]` before `[$j]`), carrying
    /// `$i`: only a second `Index` consumes it.
    Row(u32),
    /// A `Str` constant (`"key-"` in `"key-$i"`): only an interpolation of it
    /// and one `Int` consumes it.
    StrConst(u32),
    /// The interpolation of the `Str` constant at this index and an `Int`
    /// (`"key-$i"`), carrying the `Int`: only a hash store's key consumes it,
    /// and the store's helper writes the key's text itself.
    IntKey(u32),
    /// The interpolation `"<a>$i<b>"` of two `Str` constants around an `Int`,
    /// carrying the `Int`: only an append to an append-only `Str` slot
    /// consumes it, as three appends (#19751).
    IntWrap(u32, u32),
    /// A read of the append-only `Str` slot at this index (`$s ~= $sep`):
    /// only an append to another such slot consumes it (#19751).
    StrSlot(u32),
    /// A `Str` list loop's variable, carrying the item's index: only a hash
    /// element's `++`/`--` consumes it, as the key.
    StrItem,
    /// The result of a hash element's `++`/`--`, which only a `SinkPop`
    /// consumes: its value is never read.
    Sunk,
    /// The class of the scalar-replaced construction at this index of
    /// `ObjPrograms::virts`, awaiting its arguments: only that construction's
    /// `.new` consumes it (ADR-22416 D2).
    Ctor(u32),
    /// That construction's object: only the store into its declared slot
    /// consumes it.
    Virt(u32),
    /// A plain `Str` held by the `Str` value lane at this index (ADR-22513
    /// D1): a `Str` value slot's lane or a `~` result's. Only a `~` or the
    /// store into a `Str` value slot consumes it.
    StrVal(u8),
    /// The `Str` constant `i & 0xffff` of the inlined call at index `i >> 16`
    /// of `ObjPrograms::inlines` (ADR-22513 D3): only that program's `~`
    /// consumes it.
    InlineStr(u32),
    /// The `ReadStr` at op `i & 0xffff` of the inlined call at index
    /// `i >> 16`, not read yet: the `~` that consumes it reads the attribute
    /// in place (ADR-22513 D3).
    StrAttr(u32),
    /// A read of the scalar-replaced local `slot` as the receiver of a call
    /// (ADR-22539 D3): only that call consumes it.
    VirtRef(u32),
    /// A read of the carried object in local `slot` as the receiver of an
    /// `nqp::bindattr_i` / `_n` (ADR-9291 K2): only that bind consumes it.
    ObjRef(u32),
    /// The virtual temporary the call at this index of `ObjPrograms::calls`
    /// built (ADR-22539 D1): only the call the entry resolved on it
    /// consumes it.
    VTemp(u32),
    /// A read of the carried `nqp::hash()` storage in local `slot` as the
    /// receiver of a constant-key hash op (ADR-9291 K4): only that op
    /// consumes it.
    HashRef(u32),
    /// The id of a key chosen between two `Str` constants
    /// (`nqp::if(c, 'a', 'b')`, ADR-9291 K4): only a `bindkey` consumes it.
    HashKey,
}

impl K {
    pub(super) fn of(kind: SlotKind) -> K {
        match kind {
            SlotKind::Int => K::Int,
            SlotKind::Num => K::Num,
            SlotKind::Rat => K::Rat,
            // Never read as a value: the typing pass declines every read of an
            // append-only `Str` slot (`Walk::readable`).
            SlotKind::StrLen => K::Sunk,
            // Never read as a value either: only an inlined call reads a
            // carried object (`Walk::readable`, ADR-22416 D3).
            SlotKind::Obj => K::Sunk,
            // Read through its lane (`K::StrVal`), never as a machine word.
            SlotKind::Str => K::Sunk,
            // Never read at all (ADR-9291 D9).
            SlotKind::Val => K::Sunk,
        }
    }

    /// The slot kind a value of this kind stores as; `None` for a comparison
    /// result or an array.
    pub(super) fn slot_kind(self) -> Option<SlotKind> {
        match self {
            K::Int => Some(SlotKind::Int),
            K::Num => Some(SlotKind::Num),
            K::Rat => Some(SlotKind::Rat),
            K::Bool
            | K::Arr(_)
            | K::Row(_)
            | K::StrConst(_)
            | K::IntKey(_)
            | K::IntWrap(..)
            | K::StrSlot(_)
            | K::StrItem
            | K::Sunk
            | K::Ctor(_)
            | K::Virt(_)
            | K::StrVal(_)
            | K::InlineStr(_)
            | K::StrAttr(_)
            | K::VirtRef(_)
            | K::ObjRef(_)
            | K::HashRef(_)
            | K::HashKey
            | K::VTemp(_) => None,
        }
    }

    /// Whether this is an `Int` or a `Num`. A `Rat` is not: it has its own
    /// closed list of uses (ADR-22521 D2).
    pub(super) fn numeric(self) -> bool {
        matches!(self, K::Int | K::Num)
    }

    /// Whether a branch may test a value of this kind: its machine value says
    /// whether it is true. A `Rat`'s does not (its denominator is never 0,
    /// ADR-22521 D2), nor does that of a string piece, which is an index.
    pub(super) fn condition(self) -> bool {
        matches!(self, K::Int | K::Num | K::Bool)
    }

    /// Whether this is an `Int` or a `Rat`, an operand of `Rat` arithmetic.
    pub(super) fn rational(self) -> bool {
        matches!(self, K::Int | K::Rat)
    }
}

/// Whether this kind may not sit on the stack across a join: an aggregate
/// about to be subscripted, or a string piece about to be joined or keyed.
pub(super) fn k_is_pending(k: &K) -> bool {
    matches!(
        k,
        K::Arr(_)
            | K::ObjRef(_)
            | K::HashRef(_)
            | K::HashKey
            | K::Row(_)
            | K::StrConst(_)
            | K::IntKey(_)
            | K::IntWrap(..)
            | K::StrSlot(_)
            | K::StrItem
            | K::Sunk
            | K::Ctor(_)
            | K::Virt(_)
            | K::StrVal(_)
            | K::InlineStr(_)
            | K::StrAttr(_)
            | K::VirtRef(_)
            | K::VTemp(_)
    )
}
