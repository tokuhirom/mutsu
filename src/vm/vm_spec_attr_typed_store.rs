//! The store of a plain value into a scalar attribute whose declared type the
//! per-layout store kind cannot settle by itself (`has UInt $.n`,
//! `has HeapNode $.root`, `has Int:D $.k`): [`AttrStoreKind::Nominal`] and
//! [`AttrStoreKind::Definite`] (ADR-22739). Compiled bodies and the
//! `$!x = v` lane (`exec_set_local_attr_fast`) ask here after
//! [`AttrStoreKind::accepts`] said no.
//!
//! The answer for a value whose kind fixes it (a number, a string, an object
//! of one class) is remembered per layout, slot and kind until the registry
//! is written.

use super::vm_spec_body::kind_fixes_type_check;
use super::*;
use crate::value::AttrStoreKind;

/// The remembered answers of [`Interpreter::attr_store_admits`]: whether slot
/// `.1` of layout `.0` takes values of kind `.2`, valid at `generation`.
#[derive(Default)]
pub(crate) struct AttrStoreAdmits {
    answers: rustc_hash::FxHashMap<(u32, u32, u32), bool>,
    generation: Option<u64>,
}

/// The most answers kept; past them the memo starts over.
const MAX_ADMITS: usize = 4096;

/// Whether a scalar attribute's store keeps `v` exactly as it is, type checks
/// aside: an inert scalar, a plain object or an enum value.
// Cost: O(1).
pub(super) fn attr_store_payload(v: &Value) -> bool {
    v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload() || is_enum(v)
}

// Cost: O(1).
fn is_enum(v: &Value) -> bool {
    matches!(v.view(), ValueView::Enum { .. })
}

// Cost: O(1).
fn is_type_object(v: &Value) -> bool {
    matches!(v.view(), ValueView::Package(_))
}

impl Interpreter {
    /// What `$!x = Nil` stores into the attribute behind local slot `idx` of
    /// `body`: its `is default`, or the type object of its declared type.
    /// `None` for what is no private scalar attribute and for a default of
    /// `Nil`; whether the attribute takes the value is the store's to ask.
    // Cost: O(d * a), d = ancestors up to the declaring class, a = attributes
    // each declares.
    pub(super) fn spec_attr_nil_reset(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        idx: u32,
    ) -> Option<Value> {
        let (bare, true, '$') = body.local_attr_key(idx as usize)? else {
            return None;
        };
        let name = body.locals.get(idx as usize)?;
        let class = self.attr_declaring_class(self.attr_declaring_start(receiver)?, name);
        let reset = self.attr_store_nil_default(class.as_str(), bare.as_str(), '$', Value::NIL);
        attr_store_payload(&reset).then_some(reset)
    }

    /// Store `value` into the receiver's attribute behind local slot `idx`
    /// of `body` (the cached `(layout_id, slot)`), when its declared type
    /// takes `value` unchanged, as the frame's typed store would.
    /// Hands `value` back otherwise, with nothing written.
    // Cost: that of `attr_store_admits`.
    pub(super) fn spec_store_typed_object(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        idx: u32,
        (layout_id, slot): (u32, usize),
        value: Value,
    ) -> Result<(), Value> {
        if !self.attr_store_admits(body, receiver, idx, (layout_id, slot), &value) {
            return Err(value);
        }
        let Some(attributes) = Self::self_instance_attrs(receiver) else {
            return Err(value);
        };
        let key = attributes.store_slot_through(layout_id, slot, value)?;
        self.types.record_build_attr_write(&attributes, key);
        Ok(())
    }

    /// Whether the nominal type (with or without `:D`, no `where`) declared
    /// for the attribute behind local slot `idx` of `body` takes `value` as it
    /// is. `false` also for any other declaration and for what only the
    /// general store can tell: a `subset`, a sized native type, `Nil`.
    // Cost: O(1) hash probes; a first value of its kind, and an object of a
    // role or an enum value each time, one type match.
    pub(super) fn attr_store_admits(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        idx: u32,
        (layout_id, slot): (u32, usize),
        value: &Value,
    ) -> bool {
        let Some(attributes) = Self::self_instance_attrs(receiver) else {
            return false;
        };
        let kind = attributes
            .as_map()
            .layout()
            .filter(|l| l.id() == layout_id)
            .map(|l| l.store_kind(slot));
        let definite = match kind {
            Some(AttrStoreKind::Nominal) => false,
            Some(AttrStoreKind::Definite) => true,
            Some(
                AttrStoreKind::CoreInt
                | AttrStoreKind::CoreStr
                | AttrStoreKind::CoreNum
                | AttrStoreKind::CoreBool,
            ) if is_type_object(value) => false,
            _ => return false,
        };
        if value.is_nil()
            || !attr_store_payload(value)
            || (definite && !crate::runtime::types::value_is_defined(value))
        {
            return false;
        }
        let value_kind = crate::opcode::spec_profile::observed_kind(value);
        let key = (layout_id, slot as u32, value_kind);
        let by_kind = kind_fixes_type_check(value_kind);
        let generation = self.types.registry_write_generation();
        if by_kind {
            let memo = &mut self.types.attr_store_admits;
            if memo.generation != Some(generation) || memo.answers.len() >= MAX_ADMITS {
                memo.answers.clear();
                memo.generation = Some(generation);
            } else if let Some(&answer) = memo.answers.get(&key) {
                return answer;
            }
        }
        let (Some(name), Some(name_sym)) =
            (body.locals.get(idx as usize), body.local_sym(idx as usize))
        else {
            return false;
        };
        let Some(tc) = self.self_attr_type_constraint_of(receiver, name, name_sym) else {
            return false;
        };
        let (answer, remember) = self.nominal_type_admits(&tc, value);
        // (A type match may load or compose a type.)
        if by_kind && remember && self.types.registry_write_generation() == generation {
            self.types.attr_store_admits.answers.insert(key, answer);
        }
        answer
    }

    /// Whether a scalar declared `tc` takes `value`, an inert payload, and
    /// whether that holds for every value of its kind. (`false` leaves the
    /// value to the general store.)
    // Cost: O(|tc|) hash probes plus at most one type match.
    fn nominal_type_admits(&mut self, tc: &str, value: &Value) -> (bool, bool) {
        if super::vm_spec_body_typed::is_uint(tc) {
            return (self.spec_uint_check(value), false);
        }
        // `Int:D` and its kin: the kind of the bare name settles the value.
        // (The caller checked a `:D`.)
        let root = crate::runtime::types::strip_type_smiley(tc).0;
        let core = AttrStoreKind::classify(Some(root));
        if core != AttrStoreKind::Nominal {
            let answer = self.types.subsets_keep_core_names()
                && (core.accepts(value)
                    || is_type_object(value) && self.declared_type_matches(tc, value));
            return (answer, false);
        }
        // A sized native type wraps what it stores, a `subset` runs its
        // `where`.
        if crate::runtime::methods_object::native_scalar_default(root).is_some()
            || crate::runtime::native_types::is_native_int_type(root)
            || self.types.registry().subsets.contains_key(root)
        {
            return (false, true);
        }
        let plain = self.spec_plain_builtin_constraint(tc) || self.spec_plain_class_constraint(tc);
        if !plain && value.is_inert_scalar_store_payload() && !is_enum(value) {
            return (false, false);
        }
        (self.declared_type_matches(tc, value), plain)
    }
}
