//! Writable Hash elements exposed through the inherited Map list methods.

use super::*;

impl Interpreter {
    /// A mutable Hash Pair keeps the element's own cell as its value.
    // Cost: O(e + k), e = entries, k = total key bytes.
    pub(crate) fn hash_element_pairs(&self, target: &Value) -> Option<Vec<Value>> {
        let cells = target.hash_element_cells(|key, cell| (key.to_string(), cell))?;
        let ValueView::Hash(data) = target.view() else {
            return None;
        };
        Some(
            cells
                .into_iter()
                .map(|(key, cell)| Value::value_pair(data.typed_key(&key), cell))
                .collect(),
        )
    }

    /// Build the Hash's `.list`/`.List` pairs from its own element cells.
    /// Immutable Maps and bare-valued hashes retain the pure-value producer.
    // Cost: O(e + k), e = entries, k = total key bytes.
    pub(crate) fn try_hash_list_element_producer(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Value> {
        if !args.is_empty() || !crate::sym_in!(method, "list" | "List") {
            return None;
        }
        if !matches!(target.view(), ValueView::Hash(data)
            if data.declared_type.as_deref() != Some("Map") && !data.bare_values)
        {
            return None;
        }
        if self.native_lever_a_user_override_sym(target, method) {
            return None;
        }
        Some(Value::array(self.hash_element_pairs(target)?))
    }
}
