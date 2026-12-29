//! What a plain list assignment (`@x = <list>`) puts into an untyped Array,
//! for the store lanes (`vm_attr_array_store_lane`, `vm_decl_array_lane`,
//! `vm_array_reassign_lane`).

use super::*;
use crate::value::container_lock::{ContainerStructGuard, multi_mutator_threads_live};
use crate::value::{ArrayData, ArrayKind};

impl Interpreter {
    /// The elements the value on top of the stack puts into an untyped `@`
    /// container, as a new Array sharing the source's storage where it can.
    /// `None`, with the value left on the stack, for a right-hand side only
    /// the general store knows: an itemized list, a lazy or user-iterator
    /// Seq, a scalar other than a plain number, string or Bool. An error is
    /// the Seq's own (it is reified first). A Seq held elsewhere too is
    /// consumed by the store.
    // Cost: O(n), n = elements.
    pub(super) fn list_assign_contents(&mut self) -> Result<Option<Value>, RuntimeError> {
        self.own_stack_top_seq_for_store('@')?;
        let Some(rhs) = self.stack.last() else {
            return Ok(None);
        };
        // The caller looks through the elements, which another thread may be
        // restructuring under a mutable Array.
        if multi_mutator_threads_live()
            && let ValueView::Array(items, ArrayKind::Array) = rhs.view()
        {
            let private = Value::array_with_kind(private_source(&items), ArrayKind::Array);
            let private = untyped_source(&private).unwrap_or(private);
            let contents = crate::value::array_coerce::coerce_finite_to_array(private);
            return Ok(Some(contents)
                .filter(|c| matches!(c.view(), ValueView::Array(_, ArrayKind::Array))));
        }
        match rhs.view() {
            ValueView::Array(_, ArrayKind::Array | ArrayKind::List) => {}
            // One a `$` variable holds is a single element, and a slipped
            // lazy list keeps the array lazy.
            ValueView::Slip(items)
                if !rhs.slip_is_itemized()
                    && !crate::vm::vm_array_lazy_tail::is_lazy_array_slip(&items) => {}
            ValueView::Seq(body)
                if !matches!(
                    body.view(),
                    crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
                ) =>
            {
                // A Seq still to be pulled is reified first, as the general
                // path does -- except over a user iterator, which may make
                // the target a lazy array (`lazy_array_from_seq`).
                if body.needs_touch() {
                    if body.unpulled_iterator().is_some() {
                        return Ok(None);
                    }
                    // The assignment copies the values out and holds the
                    // only handle on the Seq, so a not-yet-run array
                    // `.grep` need not alias its matches to the source's
                    // slots, as in the general store (#22291).
                    crate::value::SeqBody::drop_grep_aliasing_if_unshared(&body);
                    let body = std::sync::Arc::clone(&body);
                    let rhs = rhs.clone();
                    self.pull_stored_seq(&rhs, &body)?;
                }
            }
            // One plain value is the array's only element.
            _ if super::vm_var_assign_set_local::builtin_value_type_exact_named("Any", rhs) => {
                let elems = vec![rhs.clone()];
                return Ok(Some(Value::array_with_kind(
                    crate::gc::Gc::new(ArrayData::new(elems)),
                    ArrayKind::Array,
                )));
            }
            _ => return Ok(None),
        }
        let contents = self
            .stack
            .last()
            .map(|rhs| untyped_source(rhs).unwrap_or_else(|| rhs.clone()))
            .map(crate::value::array_coerce::coerce_finite_to_array);
        Ok(contents.filter(|c| matches!(c.view(), ValueView::Array(_, ArrayKind::Array))))
    }
}

/// The elements of an Array with an element type (`my Str @a`, `has Str @!x`)
/// as an Array without one: what an assignment copies are the values, not the
/// source's type. `None` for a source with no type, and for one only the
/// general store reads: a native, shaped or lazy array, one with holes, a
/// default or a composed role.
// Cost: O(1) without an element type; else O(n), n = elements.
pub(super) fn untyped_source(rhs: &Value) -> Option<Value> {
    let ValueView::Array(items, ArrayKind::Array) = rhs.view() else {
        return None;
    };
    if items.value_type.is_none()
        || items.declared_type.is_some()
        || items.default.is_some()
        || items.shape.is_some()
        || items.initialized.is_some()
        || items.is_lazy()
        || items.composition.is_composed()
        || items.native_element_refusal().is_some()
    {
        return None;
    }
    let elems: Vec<Value> = items.iter().cloned().collect();
    Some(Value::array_with_kind(
        crate::gc::Gc::new(ArrayData::new(elems)),
        ArrayKind::Array,
    ))
}

/// `items`, or once a second mutator thread exists a copy of it made under its
/// stripe: a node the caller can look through while other threads restructure
/// the original.
// Cost: O(1); O(n) once threads exist, n = elements.
pub(super) fn private_source(items: &crate::gc::Gc<ArrayData>) -> crate::gc::Gc<ArrayData> {
    if !multi_mutator_threads_live() {
        return items.clone();
    }
    let _guard = ContainerStructGuard::acquire(crate::gc::Gc::as_ptr(items) as usize);
    crate::gc::Gc::new((**items).clone())
}

/// Whether an untyped Array keeps the elements of `new` as they are: no
/// `Nil` (it decays to the element default), no container the general store
/// fetches or decontainerizes, no element holding `old`, the Array assigned
/// to (a circular store), and no type, default or shape on `new` itself.
// Cost: O(n), n = elements.
pub(super) fn list_assign_plain(
    new: &crate::gc::Gc<ArrayData>,
    old: Option<&crate::gc::Gc<ArrayData>>,
) -> bool {
    new.value_type.is_none()
        && new.declared_type.is_none()
        && new.default.is_none()
        && new.shape.is_none()
        && !new.iter().any(|v| {
            v.is_nil()
                || !v.is_scalar_leaf()
                    && match v.view() {
                        ValueView::Proxy { .. }
                        | ValueView::VarRef { .. }
                        | ValueView::Scalar(..)
                        | ValueView::ContainerRef(..)
                        | ValueView::ContainerView(..)
                        | ValueView::HashEntryRef { .. }
                        | ValueView::LazyThunk(..)
                        | ValueView::Slip(..) => true,
                        ValueView::Array(g, _) => {
                            old.is_some_and(|old| crate::gc::Gc::ptr_eq(&g, old))
                        }
                        _ => false,
                    }
        })
}
