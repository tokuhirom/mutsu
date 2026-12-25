//! Normalizing a positional subscript before it is carried as a key string.
use super::*;

/// A positional subscript that is a `Bool`, a non-integer real or a
/// numeric enum value names the element its `Int` does (`@a[True]` is
/// `@a[1]`, `@a[1.7]` is `@a[1]`, `@a[B]` of `enum <A B>` is `@a[1]`), and so
/// does a string that is a number (`@a["1.7"]`).
/// The chained element stores carry their keys as strings, where `"False"`,
/// `"1.7"` or `"B"` would name no element; every other index passes
/// unchanged.
// Cost: O(1).
pub(crate) fn positional_index_as_int(index: Value) -> Value {
    match index.view() {
        ValueView::Bool(b) => Value::int(i64::from(b)),
        // `Inf` and `NaN` name no element and have no `Int`: they pass
        // unchanged, so the store's own check raises "Cannot convert Inf to
        // Int" instead of a wrapped `0` addressing a real slot.
        ValueView::Num(f) if !f.is_finite() => index,
        ValueView::Num(_) | ValueView::Rat(..) | ValueView::FatRat(..) => {
            Value::int(crate::runtime::to_int(&index))
        }
        ValueView::Enum { value, .. } => match value.as_index_i64() {
            Some(i) => Value::int(i),
            None => index,
        },
        ValueView::Str(s) => match crate::runtime::str_numeric::parse_raku_str_to_numeric(&s) {
            Some(n) => Value::int(crate::vm::vm_var_index_ops::numeric_index_to_int(&n)),
            None => index,
        },
        _ => index,
    }
}

/// A range of strings used as a positional subscript selects by the strings it
/// iterates (`@a["1".."3"]` is `@a["1", "2", "3"]`); every other subscript
/// passes unchanged.
// Cost: O(1), or O(n) for a range of n strings.
pub(crate) fn string_range_subscript(index: Value) -> Value {
    let is_string_range = matches!(
        index.view(),
        ValueView::GenericRange { start, end, .. } if is_str(start) && is_str(end)
    );
    if is_string_range {
        Value::array(crate::runtime::utils::value_to_list(&index))
    } else {
        index
    }
}

fn is_str(v: &Value) -> bool {
    matches!(v.view(), ValueView::Str(_))
}

/// `index` with [`positional_index_as_int`] applied, to each element when it
/// is a slice (`@a[0, 1.7]`).
// Cost: O(n), n = elements of a list subscript.
pub(crate) fn positional_indices_as_int(index: Value) -> Value {
    match index.view() {
        ValueView::Array(items, kind) if !kind.is_itemized() => Value::array(
            items
                .iter()
                .map(|item| positional_index_as_int(item.deref_container()))
                .collect(),
        ),
        _ => positional_index_as_int(index),
    }
}

/// The subscript a write through `[ ]` addresses: a string, alone or in a
/// slice, as the `Int` it numifies to. A string that is no number raises
/// `X::Str::Numeric`, as it names no element and is never a key
/// (`%h["a"] = 1`, #23434). Every other subscript passes unchanged.
// Cost: O(n), n = elements of a list subscript, or length of a string one.
pub(crate) fn positional_store_index(index: Value) -> Result<Value, RuntimeError> {
    let to_int = |v: &Value| -> Result<Value, RuntimeError> {
        if !is_str(v) {
            return Ok(v.clone());
        }
        crate::runtime::utils::check_str_numeric(v)?;
        Ok(positional_index_as_int(v.clone()))
    };
    if is_str(&index) {
        return to_int(&index);
    }
    match index.view() {
        // An itemized list is one subscript, its element count.
        ValueView::Array(items, kind) if !kind.is_itemized() && items.iter().any(is_str) => {
            let ints: Result<Vec<_>, _> = items.iter().map(to_int).collect();
            Ok(Value::array(ints?))
        }
        _ => Ok(index),
    }
}

impl Interpreter {
    /// [`positional_store_index`] of `index`, unless a user
    /// `postcircumfix:<[ ]>` could take the subscript: it is handed the
    /// string as written.
    // Cost: O(n), n = elements of a list subscript, or length of a string one.
    pub(super) fn positional_index_to_store(
        &mut self,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        let index = self.complex_subscript(string_range_subscript(index))?;
        let names_by_string = match index.view() {
            ValueView::Str(_) => true,
            ValueView::Array(items, _) => items.iter().any(is_str),
            _ => false,
        };
        if !names_by_string
            || self.user_subscript_candidate_possible(
                crate::lexical_builtin_op::postcircumfix_of_subscript(true),
                true,
            )
        {
            return Ok(index);
        }
        positional_store_index(index)
    }

    /// Replaces the `[ ]` subscript on top of the stack with its
    /// [`Self::positional_index_to_store`].
    // Cost: as `positional_index_to_store`.
    pub(super) fn positional_store_index_on_top(&mut self) -> Result<(), RuntimeError> {
        if let Some(index) = self.stack.pop() {
            let index = self.positional_index_to_store(index)?;
            self.stack.push(index);
        }
        Ok(())
    }
}
