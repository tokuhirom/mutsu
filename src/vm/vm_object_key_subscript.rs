//! `$obj{KEY}` on an object that answers it through a method: its own
//! `AT-KEY`, or `Any`'s.

use super::*;

/// The keys a `{ }` subscript that is a range names, as a List. `None` for an
/// endless range, an itemized one (it is one key) and any other subscript.
// Cost: O(1) to decline; else O(k), k = keys.
pub(crate) fn range_as_key_list(index: &Value) -> Option<Value> {
    (index.is_range() && !crate::builtins::is_infinite_range(index))
        .then(|| Value::array(crate::runtime::value_to_list(index)))
}

impl Interpreter {
    /// A range on top of the stack that is the subscript of `$h{1..2} = ...`
    /// becomes the List of its keys.
    // Cost: as `range_as_key_list`.
    pub(super) fn range_keys_on_top(&mut self) {
        if let Some(keys) = self.stack.last().and_then(range_as_key_list) {
            self.stack.pop();
            self.stack.push(keys);
        }
    }

    /// Whether the class of the object `target`, or a role mixed into it, has
    /// an `AT-KEY` of the program's.
    // Cost: O(1) amortized for an instance; O(r) for a mixin, r = its roles.
    fn has_own_at_key(&mut self, target: &Value) -> bool {
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method_including_role_of(class_name, crate::sym!("AT-KEY"))
            }
            ValueView::Mixin(..) => self.types.mixin_composes_method(target, "AT-KEY"),
            _ => false,
        }
    }

    /// `target{index}` for the kinds of key that the arms of the general
    /// subscript do not name: a list or a range of keys, and a single `Nil`,
    /// `Bool`, `Set`, itemized list and the like. `None` leaves the subscript
    /// to those arms.
    // Cost: O(1) to decline; else one call of `AT-KEY` per key.
    pub(super) fn object_key_subscript(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // `$bag{"a".."c"}`: a range of keys is the list of them.
        if matches!(
            target.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        ) && let Some(keys) = range_as_key_list(index)
        {
            self.stack.push(target.clone());
            self.stack.push(keys);
            self.exec_index_op_with_positional(false)?;
            return Ok(self.stack.pop());
        }
        let is_instance = matches!(target.view(), ValueView::Instance { .. });
        if !is_instance && !matches!(target.view(), ValueView::Mixin(..)) {
            return Ok(None);
        }
        let keys = match index.view() {
            // `$o{*}` of an `is Hash` instance that reads through its own
            // `AT-KEY`: each key of its storage.
            ValueView::Whatever if is_instance && self.has_own_at_key(target) => {
                let Some(storage) =
                    crate::vm::vm_storage_backed_instance::backing_container(target)
                else {
                    return Ok(None);
                };
                let keys = self.try_compiled_method_or_interpret(storage, "keys", Vec::new());
                Some(crate::runtime::value_to_list(&keys?))
            }
            ValueView::Str(_)
            | ValueView::Enum { .. }
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Junction { .. }
            | ValueView::Whatever
            | ValueView::HyperWhatever => return Ok(None),
            ValueView::Package(_) | ValueView::Instance { .. } | ValueView::Mixin(..)
                if is_instance =>
            {
                return Ok(None);
            }
            ValueView::Hash(_) if !index.hash_is_itemized() => return Ok(None),
            ValueView::Array(items, kind) if !kind.is_itemized() => Some(items.to_vec()),
            _ if index.is_range() => {
                if crate::builtins::is_infinite_range(index) {
                    return Ok(None);
                }
                Some(crate::runtime::value_to_list(index))
            }
            _ => None,
        };
        if !self.has_own_at_key(target) {
            return match keys {
                _ if !is_instance => Ok(None),
                Some(keys) => self.inherited_key_slice(target, index, keys),
                None => Ok(self.inherited_key_read(target)),
            };
        }
        let mut read =
            |key: Value| self.try_compiled_method_or_interpret(target.clone(), "AT-KEY", vec![key]);
        // A list among the keys is one key.
        match keys {
            None => read(index.clone()).map(Some),
            Some(keys) => keys
                .into_iter()
                .map(|key| read(key.into_deref()))
                .collect::<Result<Vec<_>, _>>()
                .map(|elements| Some(Value::array(elements))),
        }
    }

    /// Whether `target`, an instance without an `AT-KEY` of its own, takes no
    /// associative subscript.
    // Cost: O(m), m = the class's MRO length.
    fn refuses_keys(&mut self, target: &Value) -> bool {
        !target.is_match_instance()
            && !self.type_matches_value("Associative", target)
            // A `Capture` is not `Associative`, and answers a key all the same.
            && !crate::builtins::native_base::redirect(target, "AT-KEY")
                .is_some_and(|payload| matches!(payload.view(), ValueView::Capture { .. }))
    }

    /// `target{keys}` on an instance that inherits `AT-KEY`: a range of keys
    /// of an `is Hash` instance is the slice of its storage.
    // Cost: O(m + k), m = the class's MRO length, k = keys.
    fn inherited_key_slice(
        &mut self,
        target: &Value,
        index: &Value,
        keys: Vec<Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        if let ValueView::Instance { class_name, .. } = target.view()
            && self.refuses_keys(target)
        {
            let refusal =
                |_| super::vm_var_index_ops::make_assoc_indexing_failure(class_name.as_str());
            return Ok(Some(Value::array(keys.iter().map(refusal).collect())));
        }
        if !index.is_range() {
            return Ok(None);
        }
        self.stack.push(target.clone());
        self.stack.push(Value::array(keys));
        self.exec_index_op_with_positional(false)?;
        Ok(self.stack.pop())
    }

    /// `target{...}`, one key, on an instance that inherits `AT-KEY`.
    // Cost: O(m), m = the class's MRO length.
    fn inherited_key_read(&mut self, target: &Value) -> Option<Value> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        self.refuses_keys(target)
            .then(|| super::vm_var_index_ops::make_assoc_indexing_failure(class_name.as_str()))
    }
}
