//! `nqp::getattr` / `bindattr` of a Scalar container's `'$!descriptor'`
//! (ADR-20492).
//!
//! A Scalar container is a `ContainerCell`, which keeps the descriptor's
//! facts itself: the `of`-type in its constraint record, `is default`, the
//! declared name. Reading `$!descriptor` answers a view built from them, of
//! the standard `ContainerDescriptor` / `ContainerDescriptor::Untyped` class,
//! unless a custom descriptor is bound, which is answered as it was bound.
//!
//! Binding a standard descriptor writes its `of` and `default` back onto the
//! cell and drops any custom one. Binding an object of any other class makes
//! it the cell's descriptor hook: every later store through the cell runs the
//! descriptor protocol against it (`Interpreter::cell_store_descriptor_hook`).

use super::*;

/// Whether `class` names one of the descriptor classes whose store protocol
/// is the plain one: rakudo's Scalar skips `assigned`/`next` for exactly
/// these (`setup_scalar_contspec`'s `store`).
// Cost: O(1).
pub(crate) fn is_standard_descriptor_class(class: Symbol) -> bool {
    matches!(
        class.as_str(),
        "ContainerDescriptor" | "ContainerDescriptor::Untyped" | "ContainerDescriptor::IsolatedMatch"
    )
}

/// The cell a Scalar `'$!descriptor'` access reaches through `obj`: a
/// `ContainerRef` that does not merely hold an Array or Hash (whose own
/// descriptor `nqp_descriptor` answers). A binding cell (#9237) stands for
/// the container it holds (#21329).
// Cost: O(1 + c), c = binding cells in front of the container.
pub(super) fn scalar_descriptor_cell(obj: &Value) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    let ValueView::ContainerRef(cell) = obj.view() else {
        return None;
    };
    let cell = &Interpreter::value_cell_of(&cell);
    if !obj.container_ref_is_itemized()
        && matches!(cell.load().view(), ValueView::Array(..) | ValueView::Hash(_))
    {
        return None;
    }
    Some(cell.clone())
}

impl Interpreter {
    /// The `'$!descriptor'` of the Scalar container `cell`.
    // Cost: O(1).
    pub(super) fn nqp_scalar_descriptor(cell: &crate::gc::Gc<crate::value::ContainerCell>) -> Value {
        if let Some(hook) = crate::value::cell_descriptor_hook::descriptor_hook(cell) {
            return hook;
        }
        let of = crate::value::lookup_container_constraint(cell)
            .filter(|t| !matches!(t.as_str(), "Mu" | "Any"));
        let class = if of.is_some() {
            "ContainerDescriptor"
        } else {
            "ContainerDescriptor::Untyped"
        };
        let mut attrs = crate::value::AttrMap::with_capacity(5);
        // No live container: the view's `of` / `default` answer its own
        // attributes, a snapshot of the cell's facts.
        attrs.insert(Symbol::intern("container"), Value::package(Symbol::intern("Any")));
        let name = cell
            .descriptor_name()
            .map_or_else(|| "<anon>".to_string(), |s| s.as_str().to_string());
        attrs.insert(Symbol::intern("name"), Value::str(name));
        attrs.insert(Symbol::intern("dynamic"), Value::FALSE);
        let of_type = Value::package(Symbol::intern(of.as_deref().unwrap_or("Mu")));
        attrs.insert(Symbol::intern("of"), of_type);
        let default = cell
            .default_value()
            .unwrap_or_else(|| Value::package(Symbol::intern(of.as_deref().unwrap_or("Any"))));
        attrs.insert(Symbol::intern("default"), default);
        Value::make_instance_without_destroy(Symbol::intern(class), attrs)
    }

    /// `nqp::bindattr($scalar, Scalar, '$!descriptor', $desc)`.
    // Cost: O(1).
    pub(super) fn nqp_bind_scalar_descriptor(
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        desc: &Value,
    ) -> Result<(), RuntimeError> {
        if let ValueView::Instance { class_name, .. } = desc.view()
            && is_standard_descriptor_class(class_name)
        {
            Self::write_back_standard_scalar_descriptor(cell, desc);
            return Ok(());
        }
        if matches!(desc.view(), ValueView::Package(_) | ValueView::Nil) {
            return Err(RuntimeError::new(
                "nqp::bindattr: a Scalar's '$!descriptor' must be bound to a concrete descriptor"
                    .to_string(),
            ));
        }
        crate::value::cell_descriptor_hook::set_descriptor_hook(cell, desc.clone());
        Ok(())
    }

    /// Install a standard descriptor's `of` and `default` on `cell`, dropping
    /// any custom descriptor it had.
    // Cost: O(1).
    pub(crate) fn write_back_standard_scalar_descriptor(
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        desc: &Value,
    ) {
        crate::value::cell_descriptor_hook::clear_descriptor_hook(cell);
        let ValueView::Instance { attributes, .. } = desc.view() else {
            return;
        };
        let map = attributes.as_map();
        let owner = Some(Symbol::intern("ContainerDescriptor"));
        let attr = |name: &str| {
            Self::attr_key_in_map(owner, Symbol::intern(name), true, '$', &map)
                .and_then(|key| map.get(key))
        };
        if let Some(ValueView::Package(of)) = attr("of").map(Value::view)
            && !crate::sym_in!(of, "Mu" | "Any")
        {
            crate::value::register_container_constraint(cell, of.as_str());
        }
        if let Some(default) = attr("default")
            && !matches!(default.view(), ValueView::Package(_))
        {
            cell.set_default(default.clone());
        }
    }
}
