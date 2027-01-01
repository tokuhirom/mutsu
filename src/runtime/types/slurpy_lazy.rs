//! The arguments of a `*@` slurpy whose elements are not here yet (#23268): a
//! deferred `.map`/`.grep`/`gather` inside a list argument, a lazy list, and
//! the lazy tail of an `Array`. [`flatten_into_slurpy`] is pure code, so it can
//! neither run a producer nor keep a list lazy; the binder asks here first.

use super::flatten_into_slurpy;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// Bind a single argument whose elements have yet to be read (#24307).
/// A sigilless parameter keeps the Seq. An array parameter requests the
/// same cached List view as `.cache` (ADR-0038), so the caller can still
/// read the elements. Copying and attribute assignment need the ordinary
/// binder, as does coercion of a sigilless parameter.
// Cost: O(t + r), t = parameter traits, r = reified prefix of a lazy Array.
pub(super) fn deferred_onearg(pd: &crate::ast::ParamDef, single: &Value) -> Option<Value> {
    match single.view() {
        ValueView::Seq(body) if body.is_map_grep_source() || body.is_gather_source() => {
            if pd.sigilless {
                return pd.type_constraint.is_none().then(|| Value::seq_body(body.clone()));
            }
            if matches!(body.view(), crate::value::SeqView::List | crate::value::SeqView::ItemList)
                || pd.traits.iter().any(|t| t == "copy")
                || crate::value::attr_twigil_base(&pd.name).is_some()
            {
                return None;
            }
            body.mark_cache_requested();
            Some(Value::seq_list_view(&body))
        }
        // `Channel.list`: its elements are still to be sent (#26049). `+@a` is
        // an Array that reads them as they are asked for; a copy has them all.
        ValueView::LazyList(ll)
            if ll.is_unfinished_pull() && !ll.is_genuinely_lazy() && !ll.is_from_gather() =>
        {
            if pd.sigilless {
                Some(single.clone())
            } else if pd.traits.iter().any(|t| t == "copy") {
                None
            } else {
                Some(Value::lazy_tailed_array(single.clone()))
            }
        }
        ValueView::LazyList(ll) if ll.is_genuinely_lazy() || ll.is_from_gather() => {
            if pd.sigilless {
                Some(single.clone())
            } else {
                Some(Value::lazy_list(crate::gc::Gc::new(ll.with_list_context())))
            }
        }
        // An Array with a lazy tail or an unbounded Range is an Array
        // to `+@a` and a List to `+a` (#23268).
        _ => lazy_slurpy_part(single).map(|part| {
            if pd.sigilless {
                Interpreter::lazy_list_context(part)
            } else {
                Value::lazy_tailed_array(part)
            }
        }),
    }
}

/// The lazy list `value` reads its elements from when they cannot all be
/// taken now: a genuinely lazy list, an unbounded Range, or an `Array` whose
/// lazy tail is still to pull. `None` for anything else, an itemized list
/// included: a slurpy keeps that as one element.
// Cost: O(1); O(r) for an `Array` with a tail, r = elements it already holds.
pub(crate) fn lazy_slurpy_part(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::LazyList(ll) => {
            (ll.renders_lazy_placeholder() && !ll.itemized).then(|| value.clone())
        }
        ValueView::Array(_, kind) if !kind.is_itemized() => Interpreter::lazy_array_view(value),
        _ => crate::runtime::unbounded_range::lazy_list(value)
            .map(|ll| Value::lazy_list(crate::gc::Gc::new(ll))),
    }
}

/// Whether the argument source `name` is a `$` variable: `@a`, `%h`, `&f` and
/// the sigilless `\x` bind what they name, so a slurpy flattens it.
// Cost: O(1).
pub(crate) fn names_a_scalar(name: &str) -> bool {
    !name.starts_with(['@', '%', '&'])
        && crate::runtime::term_names::term_spelling(name).is_none()
}

/// Whether the raw argument `arg` is a `$` variable holding a lazy list or an
/// `Array` with a lazy tail: a slurpy takes what a Scalar holds as one element.
// Cost: O(1).
pub(crate) fn is_scalar_held_lazy(arg: &Value) -> bool {
    let Some((name, held, _)) = super::indexed_varref_from_value(arg) else {
        return false;
    };
    names_a_scalar(&name)
        && matches!(
            held.view(),
            ValueView::LazyList(_) | ValueView::Array(_, crate::value::ArrayKind::Lazy)
        )
}

/// The elements of a list a `*@` slurpy flattens through at any depth: an
/// un-itemized List or Seq, or a Slip. An `Array` gives its own elements only.
// Cost: O(1).
fn with_flattened_elements<R>(value: &Value, read: impl FnOnce(&[Value]) -> R) -> Option<R> {
    match value.view() {
        ValueView::Array(items, kind) if !kind.is_itemized() && !kind.is_real_array() => {
            Some(read(&items))
        }
        ValueView::Seq(items) if !value.is_item_seq() => Some(read(&items)),
        ValueView::Slip(items) => Some(read(&items)),
        _ => None,
    }
}

/// Whether flattening `value` reaches a lazy part ([`lazy_slurpy_part`]).
// Cost: O(e), e = nested elements.
fn reaches_lazy_part(value: &Value) -> bool {
    lazy_slurpy_part(value).is_some()
        || with_flattened_elements(value, |items| items.iter().any(reaches_lazy_part))
            .unwrap_or(false)
}

/// Collect one `*@` argument that is lazy, or holds a lazy list where the
/// slurpy flattens, into `items`: each lazy part is kept whole and its index
/// noted in `lazy_slots`, everything around it is flattened. Answers `false`,
/// having added nothing, when there is no lazy part.
// Cost: O(e * d), e = nested elements, d = their depth.
pub(crate) fn collect_lazy_slurpy_arg(
    arg: &Value,
    items: &mut Vec<Value>,
    lazy_slots: &mut Vec<usize>,
) -> bool {
    if let Some(part) = lazy_slurpy_part(arg) {
        lazy_slots.push(items.len());
        items.push(part);
        return true;
    }
    if !reaches_lazy_part(arg) {
        return false;
    }
    with_flattened_elements(arg, |elems| {
        for elem in elems {
            if !collect_lazy_slurpy_arg(elem, items, lazy_slots) {
                flatten_into_slurpy(std::slice::from_ref(elem), items);
            }
        }
    });
    true
}

/// Whether `arg` holds, where a `*@` slurpy flattens, a Seq whose elements
/// pure code cannot see yet: its reader has to pull them first
/// ([`Interpreter::pull_nested_slurpy_seqs`]).
// Cost: O(e), e = nested elements.
pub(crate) fn holds_deferred_seq(arg: &Value) -> bool {
    with_flattened_elements(arg, |items| {
        items.iter().any(|v| {
            matches!(v.view(), ValueView::Seq(body)
                | ValueView::HyperSeq(body)
                | ValueView::RaceSeq(body) if body.is_map_grep_source() || body.is_gather_source())
                || holds_deferred_seq(v)
        })
    })
    .unwrap_or(false)
}

impl Interpreter {
    /// Run `pull`, which runs a producer while a signature binds. The callee's
    /// slots are already in place then, but `current_code` still names the
    /// caller's code, so refreshing the caller's slots from a producer's
    /// captured writes (`{ $n++ }`) would index the wrong frame. The writes
    /// stay queued for the call site to apply.
    // Cost: O(1) plus `pull`.
    pub(super) fn pulling_for_binding<R>(&mut self, pull: impl FnOnce(&mut Self) -> R) -> R {
        let caller_code = std::mem::replace(&mut self.current_code, 0);
        let result = pull(self);
        self.current_code = caller_code;
        result
    }

    /// `list`, a lazy list, as the `List` a parameter binds.
    // Cost: O(1).
    pub(crate) fn lazy_list_context(list: Value) -> Value {
        match list.view() {
            ValueView::LazyList(ll) => {
                Value::lazy_list(crate::gc::Gc::new(ll.with_list_context()))
            }
            _ => list,
        }
    }

    /// Run every deferred Seq a `*@` slurpy flattens through *inside* `arg`,
    /// so that [`flatten_into_slurpy`] sees its elements. The argument itself
    /// is left to the caller. With `consume`, the slurpy is the Seq's one
    /// read, as binding is; a candidate check only looks.
    // Cost: O(e) plus the pulls, e = nested elements.
    pub(crate) fn pull_nested_slurpy_seqs(
        &mut self,
        arg: &Value,
        consume: bool,
    ) -> Result<(), RuntimeError> {
        let nested = with_flattened_elements(arg, |items| {
            items
                .iter()
                .filter(|v| with_flattened_elements(v, |_| ()).is_some())
                .cloned()
                .collect::<Vec<_>>()
        });
        for elem in nested.into_iter().flatten() {
            self.pull_argument_seq(&elem, true)?;
            self.pull_nested_slurpy_seqs(&elem, consume)?;
            if consume && let ValueView::Seq(body) = elem.view() {
                body.consume_pulled();
            }
        }
        Ok(())
    }
}
