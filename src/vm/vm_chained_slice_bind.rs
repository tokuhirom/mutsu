//! `:=` into a chained subscript that holds a slice (`@s[0][0,1] := (7,8)`,
//! `@s[0,1][0] := 7`, #18535).
//!
//! Rakudo binds a last-level slice element by element into the container the
//! inner subscripts reach, when that container takes the bind: a real `Array`
//! for a positional slice, a `Hash` for an associative one. Every other
//! receiver -- an `Int`, a `List`, a `Hash` asked for a positional slice --
//! and a slice at an inner level throw `X::Bind` ("Cannot use bind operator
//! with this left-hand side").

use super::*;

/// What a chained bind with a slice does.
pub(super) enum ChainedSliceBind {
    /// No level is a slice, and the container is no Buf: the ordinary single-element bind applies.
    NotASlice,
    /// The bind is refused with `X::Bind`.
    Refused,
    /// Bind each `(key, value)` at the last level.
    PerKey(Vec<(Value, Value)>),
}

/// Whether a subscript value names several elements.
// Cost: O(1).
fn is_slice(index: &Value) -> bool {
    matches!(index.view(), ValueView::Array(..))
}

impl Interpreter {
    /// Classify a chained `:=` whose indices are `indices` (innermost first),
    /// rooted at `root`, binding the marker `bind` (see
    /// [`crate::vm::vm_var_assign_ops::bind_index_marker`]).
    // Cost: O(d + k + e), d = subscript levels, k = keys of the last-level
    // slice or range, e = elements of the bound value.
    pub(super) fn classify_chained_slice_bind(
        &mut self,
        root: Option<Value>,
        indices: &[Value],
        positional_flags: &[bool],
        bind: &Value,
    ) -> Result<ChainedSliceBind, RuntimeError> {
        let Some((last, inner)) = indices.split_last() else {
            return Ok(ChainedSliceBind::NotASlice);
        };
        if inner.iter().any(is_slice) {
            return Ok(ChainedSliceBind::Refused);
        }
        let mut container = root.clone();
        for (level, index) in inner.iter().enumerate() {
            let positional = positional_flags.get(level).copied().unwrap_or(true);
            let key = if positional {
                crate::vm::vm_positional_index_key::positional_index_as_int(index.clone())
                    .to_string_value()
            } else {
                index.to_string_value()
            };
            let _structure = root
                .as_ref()
                .and_then(crate::vm::vm_var_deferred_token::chain_read_guard);
            container = container.as_ref().and_then(|c| {
                crate::vm::vm_var_assign_bind_path::subscript_peek_step(c, &key, positional)
            });
        }
        // An element of a Buf has no container to bind.
        if container.as_ref().is_some_and(|c| {
            crate::runtime::buf_elements::is_buffer_with_elements(c.deref_container().descalarize())
        }) {
            return Ok(ChainedSliceBind::Refused);
        }
        let positional = positional_flags.get(inner.len()).copied().unwrap_or(true);
        let range = positional
            .then(|| crate::vm::vm_var_assign_index_named::finite_int_range_as_list(last))
            .flatten();
        let ValueView::Array(keys, ..) = range.as_ref().unwrap_or(last).view() else {
            return Ok(ChainedSliceBind::NotASlice);
        };
        // A missing container comes into being with the bind.
        let takes_bind = container.is_none_or(|c| match c.deref_container().descalarize().view() {
            ValueView::Nil | ValueView::Package(_) => true,
            ValueView::Array(_, kind) => {
                positional
                    && !matches!(
                        kind,
                        crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
                    )
            }
            ValueView::Hash(_) => !positional,
            _ => false,
        });
        if !takes_bind {
            return Ok(ChainedSliceBind::Refused);
        }
        let (value, _) = Self::unwrap_bind_index_value(bind.clone());
        // The elements of an Array are bound with their containers.
        let cells = Self::array_element_cells(&value.clone().into_deref().into_descalarized());
        let aliases = cells.is_some();
        let values = match cells {
            Some(cells) => cells,
            None => self.assignment_rhs_values(&value)?,
        };
        let keys = keys.items().to_vec();
        let pairs = keys
            .into_iter()
            .enumerate()
            .map(|(i, key)| {
                // An element of a list binds the value, not a source
                // variable's container: rakudo leaves `@s[0][0,1] := ($a, $b)`
                // unaliased.
                let value = match values.get(i) {
                    Some(cell) if aliases => cell.clone(),
                    Some(value) => value.deref_container(),
                    None => Value::NIL,
                };
                (
                    key,
                    crate::vm::vm_var_assign_ops::bind_index_marker(
                        value,
                        Value::array(Vec::new()),
                    ),
                )
            })
            .collect();
        Ok(ChainedSliceBind::PerKey(pairs))
    }
}
