//! [`PackedRow`]: a method row as the table keeps it at run time (#19798).
//!
//! The families write their rows as [`MethodRow`]s, whose `owner` and `name`
//! are `&'static str`s. In a position-independent executable every such
//! pointer is a relocation the dynamic loader writes at start-up, and the
//! table's ~3,800 rows (plus [`super::table_const::ALL`]'s pointer to each)
//! were the largest share of mutsu's start-up relocations. The table now
//! keeps each row by value and without a pointer: its owner, name and named
//! arguments are indices into packed string tables, and its handler is an
//! index into the table of its kind ([`HandlerKind`]). So only the function
//! pointers themselves need the loader, next to each other in 8 bytes each
//! (#19197). The family statics are read only by compile-time evaluation, so
//! they leave the binary.

use super::row::{Handler, MethodRow, RowFlags};
use super::table_const::{
    FRAME_FNS, INTERP_FNS, MUT_FNS, NAMED_FNS, NAMED_KEYS, NAMES, NARROW_FNS, OWNER_NAMES,
    PURE_FIRST_FNS, PURE_FNS, U,
};
use crate::value::{RuntimeError, Value};
use std::sync::atomic::{AtomicU16, Ordering};

/// Which variant of [`Handler`] a row's handler is, and so which table of
/// function pointers holds it.
#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub(super) enum HandlerKind {
    Pure,
    Narrow,
    Named,
    Interp,
    InterpPureFirst,
    Mut,
    Frame,
}

impl HandlerKind {
    /// The number of kinds.
    pub(super) const COUNT: usize = 7;

    // Cost: O(1).
    pub(super) const fn of(handler: &Handler) -> Self {
        match handler {
            Handler::Pure(_) => HandlerKind::Pure,
            Handler::Narrow(_) => HandlerKind::Narrow,
            Handler::Named(_) => HandlerKind::Named,
            Handler::Interp(_) => HandlerKind::Interp,
            Handler::InterpPureFirst(..) => HandlerKind::InterpPureFirst,
            Handler::Mut(_) => HandlerKind::Mut,
            Handler::Frame(..) => HandlerKind::Frame,
        }
    }
}

/// One built-in method, as [`super::row()`] hands it out.
#[derive(Clone, Copy)]
pub(crate) struct PackedRow {
    /// The number of positional arguments the row takes.
    pub(crate) arity: u8,
    kind: HandlerKind,
    /// The handler's index in the table of its kind.
    slot: u16,
    pub(crate) flags: RowFlags,
    /// Where the row's named arguments start in [`NAMED_KEYS`].
    named_start: u16,
    /// How many it binds.
    named_len: u16,
    /// The row's index in [`NAMES`].
    name: u16,
    /// The row's index in [`OWNER_NAMES`].
    owner: u16,
}

impl PackedRow {
    /// `row` with its name and owner at `name` and `owner` of the sorted
    /// tables, its handler at `slot` of the table of its kind and its named
    /// arguments from `named_start` on in [`NAMED_KEYS`].
    // Cost: O(1); compile time only.
    pub(super) const fn pack(
        row: &MethodRow,
        name: u16,
        owner: u16,
        slot: u16,
        named_start: u16,
    ) -> Self {
        PackedRow {
            arity: row.arity,
            kind: HandlerKind::of(&row.handler),
            slot,
            flags: row.flags,
            named_start,
            named_len: row.named.len() as u16,
            name,
            owner,
        }
    }

    /// The method's implementation.
    // Cost: O(1).
    #[inline]
    pub(crate) fn handler(&self) -> Handler {
        let slot = usize::from(self.slot);
        match self.kind {
            HandlerKind::Pure => Handler::Pure(PURE_FNS[slot]),
            HandlerKind::Narrow => Handler::Narrow(NARROW_FNS[slot]),
            HandlerKind::Named => Handler::Named(NAMED_FNS[slot]),
            HandlerKind::Interp => Handler::Interp(INTERP_FNS[slot]),
            HandlerKind::InterpPureFirst => {
                let (pure, interp) = PURE_FIRST_FNS[slot];
                Handler::InterpPureFirst(pure, interp)
            }
            HandlerKind::Mut => Handler::Mut(MUT_FNS[slot]),
            HandlerKind::Frame => {
                let (frame, interp) = FRAME_FNS[slot];
                Handler::Frame(frame, interp)
            }
        }
    }

    /// Whether the row's handler can be run without an interpreter.
    // Cost: O(1).
    #[inline]
    pub(crate) const fn is_pure(&self) -> bool {
        matches!(
            self.kind,
            HandlerKind::Pure | HandlerKind::Narrow | HandlerKind::Named
        )
    }

    /// Whether the row's handler may need an interpreter to answer (a
    /// [`Handler::InterpPureFirst`] whose pure half declines does).
    // Cost: O(1).
    #[inline]
    pub(crate) const fn needs_interp(&self) -> bool {
        matches!(
            self.kind,
            HandlerKind::Interp | HandlerKind::InterpPureFirst | HandlerKind::Frame
        )
    }

    /// The named arguments the row binds ([`MethodRow::named`]).
    // Cost: O(1), and O(1) per name.
    #[inline]
    pub(crate) fn named(&self) -> impl Iterator<Item = &'static str> {
        let start = usize::from(self.named_start);
        (start..start + usize::from(self.named_len)).map(|i| NAMED_KEYS.get(i))
    }

    /// Whether the row binds any named argument.
    // Cost: O(1).
    #[inline]
    pub(crate) const fn binds_named(&self) -> bool {
        self.named_len != 0
    }

    /// The method's name.
    // Cost: O(1).
    #[inline]
    pub(crate) fn name(&self) -> &'static str {
        NAMES.get(usize::from(self.name))
    }

    /// The type Rakudo declares the method on (a key of its `^method_table`).
    // Cost: O(1).
    #[inline]
    pub(crate) fn owner(&self) -> &'static str {
        OWNER_NAMES.get(usize::from(self.owner))
    }

    /// Bind ordinary named parameters by value; capture relays keep cells.
    // Cost: O(n + k), n = named arguments, k = copied key bytes. Rakudo: O(n) -- see #9252.
    pub(super) fn bind_named<'a>(&self, args: &'a [Value]) -> std::borrow::Cow<'a, [Value]> {
        if self.flags.contains(RowFlags::RAW_NAMED) {
            std::borrow::Cow::Borrowed(args)
        } else {
            crate::value::call_args::read_named_args(args)
        }
    }

    /// The arities the table registers the row at: its own, or for a slurpy
    /// row every one from its own up to 7.
    // Cost: O(1).
    pub(crate) fn arities(&self) -> std::ops::RangeInclusive<u8> {
        if self.flags.contains(RowFlags::SLURPY) {
            self.arity..=7
        } else {
            self.arity..=self.arity
        }
    }

    /// The error the type object `type_name` gets from this row, when its
    /// invocant is `:D` ([`RowFlags::DEFINITE`], [`RowFlags::DEFINITE_MULTI`]);
    /// `None` when the row says nothing about a type object, so the call goes
    /// on to the next candidate.
    // Cost: O(n), n = chars of the message.
    pub(crate) fn type_object_refusal(&self, type_name: &str) -> Option<RuntimeError> {
        let (owner, name) = (self.owner(), self.name());
        if self.flags.contains(RowFlags::DEFINITE) {
            Some(RuntimeError::parameter_invalid_concreteness(
                owner, type_name, name, "self", true, true,
            ))
        } else if self.flags.contains(RowFlags::IMMUTABLE) {
            Some(crate::runtime::methods_signature_errors::make_x_immutable_error(name, owner))
        } else if self.flags.contains(RowFlags::DEFINITE_MULTI) {
            Some(
                crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                    name,
                    type_name,
                    false,
                    "",
                    &[],
                ),
            )
        } else {
            None
        }
    }
}

/// What a row's method name alone says about calling it: the per-call
/// questions `dispatch::call` and the built-in site arm used to answer by
/// comparing the name against fixed lists on every call (#14633). The bits are
/// computed once per name, from the very predicates that own the
/// lists, so the two cannot drift.
pub(crate) mod name_fact {
    /// [`crate::value::container_read::is_leaf_structure_read`].
    pub(crate) const LEAF_READ: u16 = 1;
    /// [`crate::value::container_read::is_element_sample_read`].
    pub(crate) const SAMPLE_READ: u16 = 1 << 1;
    /// One of [`crate::builtins::method_table::ANY_VIA_ITERATOR`].
    pub(crate) const VIA_ITERATOR: u16 = 1 << 2;
    /// [`crate::builtins::method_table::native_array_result::retypes`].
    pub(crate) const RETYPES: u16 = 1 << 3;
    /// [`crate::runtime::Interpreter::renders_receiver_elements`].
    pub(crate) const RENDERS_ELEMENTS: u16 = 1 << 4;
    /// The method is `VAR`.
    pub(crate) const VAR: u16 = 1 << 5;
    /// [`crate::runtime::proxy_store::computes_with_elements`].
    pub(crate) const COMPUTES_ELEMENTS: u16 = 1 << 6;
    /// [`crate::runtime::count_argument::reads_counts`].
    pub(crate) const READS_COUNTS: u16 = 1 << 7;
    /// `Cool` reads the text of the receiver
    /// ([`crate::builtins::method_table::reads_receiver_text`]).
    pub(crate) const READS_TEXT: u16 = 1 << 8;
}

impl PackedRow {
    /// The [`name_fact`] bits of the row's method name.
    // Cost: O(1) after the first call for the name; that call is `facts_of`.
    #[inline]
    pub(crate) fn name_facts(&self) -> u16 {
        // Filled name by name: a short program asks about a few of the 1,600,
        // and working all of them out took it as long as parsing (#19197). A
        // lost race stores the same bits.
        static FACTS: [AtomicU16; U] = [const { AtomicU16::new(0) }; U];
        const KNOWN: u16 = 1 << 15;
        let slot = &FACTS[usize::from(self.name)];
        let facts = slot.load(Ordering::Relaxed);
        if facts & KNOWN != 0 {
            return facts & !KNOWN;
        }
        let facts = facts_of(self.name());
        slot.store(facts | KNOWN, Ordering::Relaxed);
        facts
    }
}

// Cost: O(1) (fixed lists).
#[cold]
fn facts_of(name: &str) -> u16 {
    use name_fact::*;
    let mut facts = 0;
    for (holds, bit) in [
        (
            crate::value::container_read::is_leaf_structure_read(name),
            LEAF_READ,
        ),
        (
            crate::value::container_read::is_element_sample_read(name),
            SAMPLE_READ,
        ),
        (super::ANY_VIA_ITERATOR.contains(&name), VIA_ITERATOR),
        (super::native_array_result::retypes(name), RETYPES),
        (
            crate::runtime::proxy_store::computes_with_elements(name),
            COMPUTES_ELEMENTS,
        ),
        (
            crate::runtime::Interpreter::renders_receiver_elements(name),
            RENDERS_ELEMENTS,
        ),
        (name == "VAR", VAR),
        (
            crate::runtime::count_argument::reads_counts(crate::symbol::Symbol::intern(name)),
            READS_COUNTS,
        ),
        (super::reads_receiver_text(name), READS_TEXT),
    ] {
        if holds {
            facts |= bit;
        }
    }
    facts
}
