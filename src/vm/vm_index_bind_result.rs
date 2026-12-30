//! The value of an element-bind expression (#18260, #18540).
//!
//! `(%h<k> := (1, 2).Seq)` is the bound `Seq` itself, as the element now is.
//! The store keeps a bound element in a shared cell (a `ContainerRef`), which
//! reads back as a `Scalar` holding the value, so handing that cell out as the
//! expression's value itemized it: `$((1, 2).Seq)`, and a routine returning
//! `%cache{$k} := $seq` gave its caller one item instead of a list.
//!
//! `(%h<k> := $x)` is `$x`'s container, which the element and `$x` now share:
//! `my $r := (%h<k> := $x)` aliases `$x`, and its `.VAR` is a `Scalar`.

use super::*;

/// What an element-bind expression answers, decided before the store runs.
pub(crate) enum BindAnswer {
    /// The bound value itself.
    Value(Value),
    /// The container of the named source variable, which the store rebinds
    /// to the cell it seats at the element.
    Source(String),
}

/// The element that a bind seats a container at.
pub(crate) enum Seat {
    Position(usize),
    Key(Value),
}

impl Interpreter {
    /// [`crate::vm::vm_index_bind_result::bind_expression_answer`] for a store whose value sits under
    /// `indices` subscripts on the stack (`%h<a><b> := v`).
    /// Only a single element answers it: a slice bind (`@a[0, 1] := ...`,
    /// `%h<a b> := ...`, a Range or `*` subscript) answers the bound slice.
    // Cost: O(s + d), as `bind_expression_answer`, d = `indices`.
    pub(crate) fn nested_bind_expression_value(&self, indices: usize) -> Option<BindAnswer> {
        let at = self.stack.len().checked_sub(indices + 1)?;
        if !self.stack[at + 1..].iter().all(is_single_element_subscript) {
            return None;
        }
        bind_expression_answer(&self.stack[at])
    }

    /// Replace a finished store's result with what the bind answers (see
    /// [`crate::vm::vm_index_bind_result::bind_expression_answer`]). A source variable's container is
    /// the cell the store rebound it to; a source the store did not rebind to
    /// a cell leaves the result alone.
    // Cost: O(1) plus one by-name env read for a source.
    pub(crate) fn answer_bind_expression_value(&mut self, bound: Option<BindAnswer>) {
        let answer = match bound {
            Some(BindAnswer::Value(value)) => value,
            Some(BindAnswer::Source(name)) => match self.env().get(&name) {
                Some(cell) if cell.is_container_ref() => cell.clone(),
                _ => return,
            },
            None => return,
        };
        if let Some(result) = self.stack.last_mut() {
            *result = answer;
        }
    }

    /// Where an element bind (`@a[0] := @b[0]`) is about to seat a container:
    /// the subscript on top of the stack, when it names one element.
    // Cost: O(k), k = the key's length.
    pub(crate) fn bound_seat(&self, is_positional: bool) -> Option<Seat> {
        let index = self.stack.last()?;
        if !is_single_element_subscript(index) {
            return None;
        }
        let index = index.deref_container();
        if !is_positional {
            return Some(Seat::Key(index));
        }
        match index.view() {
            ValueView::Int(at) => usize::try_from(at).ok().map(Seat::Position),
            _ => None,
        }
    }

    /// Replace a finished store's result, the value of the element at `at`,
    /// with the container that was bound there: a write through
    /// `(@a[0] := @b[0])` or `($h<k> := @b[0])` reaches both.
    // Cost: O(k) plus one by-name env read without a slot, k = the key's
    // length.
    pub(crate) fn answer_bound_element(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot): (u32, Option<u32>),
        at: &Seat,
    ) {
        let root = match slot {
            Some(slot) => self.locals.get(slot as usize),
            None => self
                .env()
                .get(crate::vm::vm_value_helpers::const_str(code, name_idx)),
        };
        let seated = root.and_then(|root| {
            root.with_deref(|held| match (held.view(), at) {
                (ValueView::Array(items, _), Seat::Position(at)) => items.get(*at).cloned(),
                (ValueView::Hash(map), Seat::Key(key)) => {
                    map.get(&Self::hash_store_key(&map, key).0).cloned()
                }
                _ => None,
            })
        });
        if let Some(cell) = seated.filter(Value::is_container_ref)
            && let Some(result) = self.stack.last_mut()
        {
            *result = cell;
        }
    }
}

/// What the element-bind expression whose [`crate::vm::vm_var_assign_ops::bind_index_marker`] is
/// `val` answers: the bound value when no source names a variable, the
/// variable's (shared) container when one does, the aggregate itself for an
/// `@` or `%` variable. `None` when `val` is no marker, or for a source the
/// store does not share a cell with (an element): the store's own result
/// stands.
// Cost: O(s), s = number of sources.
pub(crate) fn bind_expression_answer(val: &Value) -> Option<BindAnswer> {
    if !crate::runtime::Interpreter::is_bind_index_value(val) {
        return None;
    }
    let (value, sources) =
        crate::vm::vm_var_assign_ops::split_bind_index_marker(val.clone()).ok()?;
    match sources.as_slice() {
        [Some(name)] if !name.contains('\0') && !name.starts_with(['@', '%', '&']) => {
            return Some(BindAnswer::Source(name.clone()));
        }
        // `(@a[1] := @x)` is `@x`, a list, not the item the element reads as.
        [Some(name)] if !name.contains('\0') && name.starts_with(['@', '%']) => {
            let list = value.deref_container();
            if matches!(list.view(), ValueView::Array(..) | ValueView::Hash(_)) {
                return Some(BindAnswer::Value(list));
            }
        }
        _ => {}
    }
    if sources.iter().any(Option::is_some)
        || value.is_container_ref()
        || value.as_varref().is_some()
    {
        return None;
    }
    Some(BindAnswer::Value(value))
}

/// Whether `idx` names exactly one element: an integer, string or number
/// key (or a variable holding one), not a list, Range, Whatever, Junction
/// or code subscript.
// Cost: O(1).
fn is_single_element_subscript(idx: &Value) -> bool {
    matches!(
        idx.deref_container().view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::Str(_)
    )
}
