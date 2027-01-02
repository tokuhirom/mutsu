//! A key subscript (`{ }`, `< >`) of a value that does not do `Associative`.
//!
//! `Any.AT-KEY` answers a Failure naming the type for every key, whatever the
//! key is, `EXISTS-KEY` answers `False` and `DELETE-KEY` refuses. The value has
//! no keys to read, so nothing here ever addresses an element: `(1, 2){1}` is
//! the Failure, never the element at 1 (#23084).

use super::*;

impl Interpreter {
    /// Whether `target` is a built-in value with no keys, so that a key
    /// subscript of it is `Any`'s. A user `method_name` an `augment` or a
    /// composed role gives the value is asked first, and answers for itself.
    // Cost: O(1) hash probes.
    pub(super) fn is_keyless_subscript_target(&mut self, target: &Value, method: &str) -> bool {
        let keyless = matches!(
            target.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
                | ValueView::Bool(_)
                | ValueView::Str(_)
                | ValueView::Version { .. }
                | ValueView::Uni(_)
                | ValueView::Array(..)
                | ValueView::Seq(_)
                | ValueView::HyperSeq(_)
                | ValueView::RaceSeq(_)
                | ValueView::LazyList(_)
                | ValueView::Slip(_)
                | ValueView::Sub(_)
                | ValueView::WeakSub(_)
                | ValueView::Routine { .. }
                | ValueView::Regex(_)
                | ValueView::RegexWithAdverbs(_)
                | ValueView::Channel(_)
                | ValueView::Promise(_)
        ) || target.is_range()
            || (matches!(target.view(), ValueView::Enum { .. })
                && Self::enum_aggregate_base(target, method).is_none());
        keyless
            && Self::aggregate_current_view(target).is_none()
            && !self.native_lever_a_user_override_sym(target, Symbol::intern(method))
    }

    /// The type name `.^name` gives a keyless value: `List`, `Array[Int]`.
    // Cost: as `.^name` of `target`.
    fn keyless_type_name(&mut self, target: &Value) -> String {
        self.dispatch_caret_name(target)
            .map(|name| name.to_string_value())
            .unwrap_or_else(|_| crate::value::types::what_type_name(target))
    }

    /// `target{index}` of a keyless value: a Failure for one key, a List of
    /// them for a slice (`5<a b>`, `(1, 2){*}`). `None` when `target` has keys.
    // Cost: O(k), k = the keys asked for; O(1) for one.
    pub(super) fn keyless_key_read(&mut self, target: &Value, index: &Value) -> Option<Value> {
        if !self.is_keyless_subscript_target(target, "AT-KEY") {
            return None;
        }
        let name = self.keyless_type_name(target);
        let failure = || RuntimeError::assoc_indexing_failure(&name);
        Some(match keys_in_slice(target, index) {
            Some(count) => Value::array((0..count).map(|_| failure()).collect()),
            None => failure(),
        })
    }

    /// A key subscript on top of the stack whose aggregate is a list, read as
    /// a container (`sub f is rw { @a<x> }`): the Failure of a plain read in
    /// place of the two. `false` leaves them.
    // Cost: O(1) for another aggregate; else as `keyless_key_read`.
    pub(super) fn refuse_key_of_list_on_top(&mut self) -> bool {
        let [.., target, index] = self.stack.as_slice() else {
            return false;
        };
        if !target.with_deref(|held| held.descalarize().is_array_view_value()) {
            return false;
        }
        let (target, index) = (target.deref_container(), index.clone());
        let Some(failure) = self.keyless_key_read(target.descalarize(), &index) else {
            return false;
        };
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(failure);
        true
    }

    /// `target{dim; ...}` of a keyless value: the first dimension already
    /// fails, once per key. Always a List, as such a subscript is a slice
    /// before 6.e.
    // Cost: O(k), k = the keys of the first dimension.
    pub(super) fn keyless_multi_dim_read(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Option<Value> {
        let read = self.keyless_key_read(target, dims.first()?)?;
        Some(match read.view() {
            ValueView::Array(..) => read,
            _ => Value::array(vec![read]),
        })
    }

    /// The refusal of `target{...}:delete` on a keyless value.
    // Cost: as `is_keyless_subscript_target`.
    pub(super) fn refuse_keyless_delete(&mut self, target: &Value) -> Result<(), RuntimeError> {
        let held;
        let target = if target.is_container_ref() {
            held = target.deref_container();
            held.descalarize()
        } else {
            target.descalarize()
        };
        if !self.is_keyless_subscript_target(target, "DELETE-KEY") {
            return Ok(());
        }
        let name = self.keyless_type_name(target);
        Err(RuntimeError::new(format!(
            "Can not remove values from a {name}"
        )))
    }
}

/// How many keys the subscript `index` of `target` asks for when it is a
/// slice, `None` when it is one key. An itemized list is one key.
// Cost: O(k), k = the keys; an endless index counts as one.
fn keys_in_slice(target: &Value, index: &Value) -> Option<usize> {
    let count = |list: &Value| {
        (!crate::builtins::methods_0arg::is_value_lazy(list))
            .then(|| crate::runtime::value_to_list(list).len())
    };
    match index.view() {
        ValueView::Array(_, kind) if kind.is_itemized() => None,
        ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_) => count(index),
        ValueView::Whatever => count(target),
        _ if index.is_range() => count(index),
        _ => None,
    }
}
