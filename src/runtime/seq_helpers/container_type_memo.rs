//! Type checks of a plain built-in `List`, `Array` or `Hash`, remembered per
//! (container kind, type) in the memo `type_accepts_memo` keeps: such a
//! container's class and roles are fixed by its built-in kind, so what it
//! holds plays no part in a nominal check.

use super::super::*;
use crate::runtime::resolution_caches::{MemoCheck, NominalAdmission};

impl Interpreter {
    /// The built-in type of a plain `List`, `Array`, `Hash` or `Seq` receiver, whose
    /// nominal type checks the scalar memo may answer exactly as it answers a
    /// plain scalar's, else `None`. Such a container's class and roles are
    /// fixed by its built-in type: what it holds plays no part in a nominal
    /// check. JSON::Fast's `jsonify` asks ~14 `nqp::istype` of every value,
    /// and each one on a Hash or Array took the full check (~19k
    /// instructions).
    ///
    /// An itemized container (`$[...]`, a Hash or Array held in a hash or
    /// array element, which is what `jsonify` mostly sees) keys apart from
    /// a bare one: it also answers `Scalar`. Anything that carries a type of
    /// its own is left out: a shaped, lazy or native array, an nqp
    /// typed list, a typed or defaulted element or key, a declared type (a
    /// `Map`, an `is`-declared container), an object hash, a bound slice or
    /// row view.
    ///
    /// A container's descriptor name (`.VAR.name`, which a `my %doc`
    /// declaration stamps as `"%doc"`) is only reflected by `.VAR.name` and
    /// error messages; no type check reads it, so a named container keys
    /// like an unnamed one. `to-json(%doc)` hands `jsonify` the declared
    /// hash itself, and refusing it cost ~19k instructions per check.
    // Cost: O(1).
    pub(crate) fn builtin_container_kind(left: &Value) -> Option<Symbol> {
        // A raw collection or an `IterationBuffer` view decodes as a list but
        // is no `List`: it smartmatches its own type only (ADR-12700).
        if left.is_iteration_buffer_view() || left.is_vm_collection() {
            return None;
        }
        // A List that still reads its elements from a Seq's core
        // (`@a.map(...).List`) keys as the List it is. A Seq handle has no
        // element type or composition of its own.
        if left.is_seq_value() {
            return match left.view() {
                ValueView::Seq(body) => match body.view() {
                    crate::value::SeqView::List => Some(crate::sym!("List")),
                    crate::value::SeqView::ItemList => Some(crate::sym!("\u{0}item:List")),
                    crate::value::SeqView::Seq => Some(crate::sym!("Seq")),
                    crate::value::SeqView::ItemSeq => Some(crate::sym!("\u{0}item:Seq")),
                },
                _ => None,
            };
        }
        // Only an Array or a Hash keys (the arms below): every other kind
        // refuses from the tag (ADR-22594).
        if !left.is_array_view_value() && !left.is_hash_view_value() {
            return None;
        }
        match left.view() {
            ValueView::Array(data, kind) => {
                use crate::value::ArrayKind;
                let plain = matches!(
                    kind,
                    ArrayKind::List | ArrayKind::Array | ArrayKind::ItemList | ArrayKind::ItemArray
                ) && data.value_type.is_none()
                    && data.key_type.is_none()
                    && data.declared_type.is_none()
                    && data.default.is_none()
                    && data.shape.is_none()
                    && data.native_storage_address().is_none()
                    && matches!(data.nqp_elem, crate::value::NqpElemKind::Object)
                    && !data.bound_slice
                    && !data.row_view
                    // A node `does` composed roles onto answers by its
                    // composition, not by its kind (#21224).
                    && !data.composition.is_composed();
                // An itemized container is also a `Scalar` to a type check,
                // so it keys apart from the bare one.
                plain.then(|| match kind {
                    ArrayKind::Array => crate::sym!("Array"),
                    ArrayKind::ItemArray => crate::sym!("\u{0}item:Array"),
                    ArrayKind::ItemList => crate::sym!("\u{0}item:List"),
                    _ => crate::sym!("List"),
                })
            }
            ValueView::Hash(data) => (data.value_type.is_none()
                && data.key_type.is_none()
                && data.declared_type.is_none()
                && data.original_keys.is_none()
                && data.default.is_none()
                && !data.composition.is_composed())
            .then(|| {
                if left.hash_is_itemized() {
                    crate::sym!("\u{0}item:Hash")
                } else {
                    crate::sym!("Hash")
                }
            }),
            _ => None,
        }
    }

    /// The memo key for `type_matches_value(constraint, value)` when `value`
    /// is a plain built-in `List`, `Array` or `Hash`
    /// ([`Self::builtin_container_kind`]): such a container's class and roles
    /// are fixed by its built-in kind, so for a nominal type the memo admits
    /// (no subset, enum or parameterization, and the name means its own type
    /// here) the kind alone decides the answer. Without it every untyped `@`
    /// parameter paid two full role walks per call (`Positional` and
    /// `PositionalBindFailover`, ~9k instructions each inside a module).
    // `constraint_sym`, when given, is `Symbol::intern(constraint)`.
    // Cost: O(1) expected: one intern (none with `constraint_sym`), one
    // admission-table probe and one scope lookup of the name.
    pub(crate) fn container_matches_memo_key(
        &mut self,
        value: &Value,
        constraint: &str,
        constraint_sym: Option<Symbol>,
    ) -> Option<(Symbol, Symbol, MemoCheck)> {
        let kind =
            Self::builtin_container_kind(value).or_else(|| typed_array_kind(value, constraint))?;
        let ty = constraint_sym.unwrap_or_else(|| Symbol::intern(constraint));
        debug_assert_eq!(ty.as_str(), constraint);
        self.nominal_memo_type_admitted(ty, true)
            .then_some((kind, ty, MemoCheck::ContainerMatches))
    }

    /// The memo key for `type_matches_value(constraint, value)` when `value` is
    /// the type object of a nominal type: like an instance, it matches by its
    /// type's registered composition alone. The value carries the type's
    /// storage name, which means the same type in every scope, so only the
    /// registry half of the admission applies to it: a type capture's stand-in,
    /// a subset, an enum and a parameterization keep the full check.
    // `constraint_sym`, when given, is `Symbol::intern(constraint)`.
    // Cost: O(1) expected: one intern (none with `constraint_sym`), two
    // admission-table probes and one scope lookup.
    pub(crate) fn type_object_matches_memo_key(
        &mut self,
        value: &Value,
        constraint: &str,
        constraint_sym: Option<Symbol>,
    ) -> Option<(Symbol, Symbol, MemoCheck)> {
        let ValueView::Package(name) = value.view() else {
            return None;
        };
        let ty = constraint_sym.unwrap_or_else(|| Symbol::intern(constraint));
        (self.nominal_type_admission(name, false).0 != NominalAdmission::Refused
            && self.nominal_memo_type_admitted(ty, true))
            .then_some((name, ty, MemoCheck::TypeObjectMatches))
    }
}

/// The key of an `Array` with an element type (`my Node @nodes`) against a
/// type that names no element type: every such array is an `Array` and does
/// what an `Array` does, whatever its elements are. `None` for a native,
/// shaped, defaulted or lazy array and for one of a declared type
/// (`is Array[Int]`), and for a constraint with an argument or a smiley.
// Cost: O(n), n = length of the constraint.
fn typed_array_kind(value: &Value, constraint: &str) -> Option<Symbol> {
    use crate::value::ArrayKind;
    if !value.is_array_view_value() || constraint.contains(['[', ':', '(']) {
        return None;
    }
    let ValueView::Array(data, kind) = value.view() else {
        return None;
    };
    let element = data.value_type.as_deref()?;
    let typed = data.key_type.is_none()
        && data.declared_type.as_deref().is_none_or(|declared| {
            declared
                .strip_prefix("Array[")
                .and_then(|rest| rest.strip_suffix(']'))
                == Some(element)
        })
        && data.default.is_none()
        && data.shape.is_none()
        && data.native_storage_address().is_none()
        && !crate::runtime::native_types::is_native_array_element_type(element)
        && matches!(data.nqp_elem, crate::value::NqpElemKind::Object)
        && !data.bound_slice
        && !data.row_view
        && !data.composition.is_composed();
    match kind {
        ArrayKind::Array if typed => Some(crate::sym!("\u{0}typed:Array")),
        ArrayKind::ItemArray if typed => Some(crate::sym!("\u{0}item:typed:Array")),
        _ => None,
    }
}
