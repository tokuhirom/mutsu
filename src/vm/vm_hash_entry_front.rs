//! `%h{$k}` where the program asks for the element's container -- the last value
//! of a block (`@w.map({ %h{$_} })`), the right side of a `:=` -- for a plain
//! Hash and a `Str` or `Int` key: the entry is asked for before the steps that
//! are about other receivers and keys.

use super::*;

impl Interpreter {
    /// Replace a plain Hash and the `Str` or `Int` key on top of the stack by
    /// the container of that entry (`Value::hash_slot_ref`: a deferred one
    /// where the Hash has no such key); `false` with nothing changed for any
    /// other target and key. An object hash encodes its key, a `Map` and the
    /// Hash of a `*%o` have no containers, and a pseudo-stash answers a miss in
    /// its own way.
    // Cost: O(k) expected, k = length of the key.
    pub(super) fn take_hash_entry(&mut self) -> bool {
        let [.., target, index] = self.stack.as_slice() else {
            return false;
        };
        let held;
        let target = if target.is_container_ref() {
            held = target.deref_container();
            &held
        } else {
            target
        };
        let ValueView::Hash(hash) = target.view() else {
            return false;
        };
        if hash.key_type.is_some() || hash.declared_type.is_some() || hash.bare_values {
            return false;
        }
        let key = index.deref_container();
        let entry = if key.is_str_value() {
            target.hash_slot_ref(&key.string_value_cow(), true)
        } else if let Some(key) = key.as_int() {
            target.hash_slot_ref(&key.to_string(), true)
        } else {
            return false;
        };
        let Some(entry) = entry else {
            return false;
        };
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(entry);
        true
    }
}
