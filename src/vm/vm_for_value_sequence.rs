//! Runtime classification of `for` sources with bare positional items.

use super::*;

impl Interpreter {
    /// Whether a `for` loop's tagged source holds VALUES rather than element
    /// containers: an immutable `List`/`ItemList`, a List subclass, or an
    /// object backed by a VM array (`IterationBuffer` and its subclasses).
    ///
    /// Such a slot is not a `Scalar`, so an item iterated out of it is not
    /// assignable unless the item is itself a container (a list built from
    /// variables, `($a, $b)`, keeps those containers; ValueList/Tuple:
    /// `$_ = 42 for @tuple` dies in raku). The decision is per item at the bind
    /// site, so a source holding both stays partly writable.
    ///
    /// Resolved from the source's runtime value, not from how the loop was
    /// written: `for $l.list`, `for @l` over a parameter bound to a `List`, and
    /// `for @l.kv` all reach the same answer, which the compiler's syntactic
    /// `source_items_are_bare` cannot give.
    // Cost: O(m), m = classes in the receiver's MRO (O(1) for native values).
    pub(super) fn for_source_is_value_sequence(
        &self,
        code: &CompiledCode,
        source: Option<&str>,
        slot: Option<u32>,
    ) -> bool {
        let Some(name) = source else {
            return false;
        };
        // A frame-local `@a` lives in its slot, not in env.
        slot.and_then(|s| self.locals.get(s as usize))
            .filter(|v| !v.is_nil())
            .map(Value::deref_container)
            .or_else(|| self.resolve_for_source_array(code, name))
            .is_some_and(|v| self.types.is_value_sequence(&v))
    }
}

impl crate::runtime::type_state::TypeState {
    /// The shape test behind [`Interpreter::for_source_is_value_sequence`].
    // Cost: O(m), m = classes in the receiver's MRO (O(1) for native values).
    fn is_value_sequence(&self, v: &Value) -> bool {
        match v.view() {
            ValueView::Array(_, kind) => kind.is_immutable_list(),
            // A range makes its items as they are read (`for $range.list`).
            // One held by a scalar variable is itemized there.
            _ if v.is_range() => true,
            ValueView::Scalar(inner) if inner.is_range() => true,
            ValueView::Instance { class_name, .. } => {
                let mro = self.mro_readonly(class_name.as_str());
                (mro.iter().any(|base| base == "List") && !mro.iter().any(|base| base == "Array"))
                    || crate::runtime::nqp_ops_list::is_iteration_buffer(v)
            }
            _ => crate::runtime::nqp_ops_list::is_iteration_buffer(v),
        }
    }
}
