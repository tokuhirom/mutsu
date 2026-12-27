//! [`PackedRow`]: a method row as the table keeps it at run time (#19798).
//!
//! The families write their rows as [`MethodRow`]s, whose `owner` and `name`
//! are `&'static str`s. In a position-independent executable every such
//! pointer is a relocation the dynamic loader writes at start-up, and the
//! table's ~3,800 rows (plus [`super::table_const::ALL`]'s pointer to each)
//! were the largest share of mutsu's start-up relocations. The table now
//! keeps each row by value, its owner and name as indices into the sorted
//! name tables the index already builds; only the handler's function
//! pointer, and a non-empty `named` list, still need the loader. The family
//! statics are read only by compile-time evaluation, so they leave the
//! binary.

use super::row::{Handler, MethodRow, RowFlags};
use super::table_const::{NAMES, OWNER_NAMES};
use crate::value::{RuntimeError, Value};

/// One built-in method, as [`super::row()`] hands it out.
#[derive(Clone, Copy)]
pub(crate) struct PackedRow {
    /// The number of positional arguments the row takes.
    pub(crate) arity: u8,
    pub(crate) handler: Handler,
    pub(crate) flags: RowFlags,
    /// The named arguments the row binds ([`MethodRow::named`]).
    pub(crate) named: &'static [&'static str],
    /// The row's index in [`NAMES`].
    name: u16,
    /// The row's index in [`OWNER_NAMES`].
    owner: u16,
}

impl PackedRow {
    /// `row` with its name and owner at `name` and `owner` of the sorted
    /// tables.
    // Cost: O(1); compile time only.
    pub(super) const fn pack(row: &MethodRow, name: u16, owner: u16) -> Self {
        PackedRow {
            arity: row.arity,
            handler: row.handler,
            flags: row.flags,
            named: row.named,
            name,
            owner,
        }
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
/// computed once per entry of [`NAMES`], from the very predicates that own the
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
    // Cost: O(1) after the first call; that call is O(m), m = method names.
    #[inline]
    pub(crate) fn name_facts(&self) -> u16 {
        name_facts_table()[usize::from(self.name)]
    }
}

// Cost: O(1) after the first call; that call is O(m), m = method names.
fn name_facts_table() -> &'static [u16] {
    static FACTS: std::sync::OnceLock<Box<[u16]>> = std::sync::OnceLock::new();
    FACTS.get_or_init(|| {
        crate::runtime::count_argument::intern_count_readers();
        (0..NAMES.len()).map(|i| facts_of(NAMES.get(i))).collect()
    })
}

// Cost: O(1) (fixed lists).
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
            crate::runtime::count_argument::name_reads_counts(name),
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
