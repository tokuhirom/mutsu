//! The arguments of a light closure call that has a `|slip` among them.

use super::vm_closure_light_def_bind::{light_def_arg_is_object, light_def_arg_is_plain_value};
use super::*;

/// The positional arguments a call's `|slip`s spread into.
pub(super) enum SpreadArgs {
    /// `f(|@a)`: the slip's own items.
    Slip(std::sync::Arc<Vec<Value>>),
    Items(Vec<Value>),
}

impl SpreadArgs {
    /// Spread `args`, the arguments of a call with a `|slip`. `None` when one
    /// of them is a named argument (a Pair the slip marked as one).
    ///
    /// A slipped slice carries its elements' own cells for an `is rw`
    /// parameter (#19780). Readonly binds take the values; the light call
    /// declines an `is rw` / `is raw` parameter, so the general call binds it
    /// to the cell.
    // Cost: O(n), n = arguments after spreading.
    pub(super) fn of(
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
        args: &[Value],
    ) -> Option<Self> {
        let is_pair =
            |a: &Value| matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..));
        // The only argument of a call with a slip is the slip.
        if let [only] = args
            && let ValueView::Slip(crate::value::SlipItems::Owned(items)) = only.view()
            && !items.iter().any(Value::is_container_ref)
        {
            if items.iter().any(is_pair) {
                return None;
            }
            return Some(Self::Slip(std::sync::Arc::clone(&items)));
        }
        let items: Vec<Value> =
            crate::vm::vm_call_helpers::spread_slip_args(code, arg_sources_idx, args)
                .into_iter()
                .map(|a| {
                    if a.is_container_ref() {
                        a.deref_container()
                    } else {
                        a
                    }
                })
                .collect();
        (!items.iter().any(is_pair)).then_some(Self::Items(items))
    }

    /// Lay `args`, the arguments of a call that names none, out in the slots
    /// of `params`: the arguments, then the items of the one it takes apart.
    /// `None` when the general binder has to answer: an argument that is no
    /// list of exactly that many items (an error, or a value with a `.Capture`
    /// of its own), one not read yet, or an item that is no plain value: a
    /// container, or a Pair (a named part).
    // Cost: O(a + p), a = arguments, p = parts.
    pub(super) fn parts(
        params: &crate::param_parts_shape::LightPartsParams,
        args: &[Value],
    ) -> Option<Self> {
        if args.len() + params.parts != params.params.len() {
            return None;
        }
        let whole = args[params.whole].unwrap_varref();
        if whole.holds_unread_list() {
            return None;
        }
        let whole = whole.deref_container().into_descalarized();
        let (items, kind) = whole.as_array()?;
        if items.len() != params.parts
            || kind == crate::value::ArrayKind::Lazy
            || !items
                .iter()
                .all(|item| light_def_arg_is_object(item) || light_def_arg_is_plain_value(item))
        {
            return None;
        }
        let mut slots = Vec::with_capacity(params.params.len());
        slots.extend_from_slice(args);
        slots[params.whole] = whole.clone();
        slots.extend(items.iter().cloned());
        Some(Self::Items(slots))
    }

    /// Lay `args`, the arguments of a call without a slip, out in the order
    /// of `params`, with the declared value for each parameter the call does
    /// not pass. `None` when the general binder has to answer: a missing
    /// required parameter, a surplus or unknown argument, a name given twice.
    // Cost: O(a * p), a = arguments, p = parameters.
    pub(super) fn fill(
        params: &crate::param_fill_shape::LightFillParams,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
        args: &[Value],
    ) -> Option<Self> {
        let descriptors = arg_sources_idx
            .and_then(|idx| code.constants[idx as usize].as_array_data())
            .map(|data| data.iter().as_slice());
        let named_at = |i: usize| {
            descriptors
                .and_then(|d| d.get(i))
                .is_some_and(crate::opcode::arg_descriptor::arg_source_entry_is_named)
        };
        let mut slots: Vec<Option<Value>> = vec![None; params.fills.len()];
        let mut next = 0;
        for (i, arg) in args.iter().enumerate() {
            let (at, value) = if named_at(i) {
                let ValueView::Pair(key, value) = arg.view() else {
                    return None;
                };
                let at = params
                    .fills
                    .iter()
                    .position(|fill| fill.key.as_deref() == Some(key.as_str()))?;
                (at, value.clone().into_deref())
            } else {
                let at = (next..params.fills.len()).find(|&at| params.fills[at].key.is_none())?;
                next = at + 1;
                (at, arg.clone())
            };
            if slots[at].replace(value).is_some() {
                return None;
            }
        }
        slots
            .into_iter()
            .zip(params.fills.iter())
            .map(|(value, fill)| value.or_else(|| fill.missing.clone()))
            .collect::<Option<Vec<Value>>>()
            .map(Self::Items)
    }
}

impl std::ops::Deref for SpreadArgs {
    type Target = [Value];

    fn deref(&self) -> &[Value] {
        match self {
            Self::Slip(items) => items,
            Self::Items(items) => items,
        }
    }
}
