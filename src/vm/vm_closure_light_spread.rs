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
    /// The arguments `stack[start..end]` as the signature takes them, one per
    /// slot the parameters have: a `|slip` spread into positionals exactly as
    /// the ordinary value call spreads it (`spread_call_args_by_syntax`), a
    /// parameter the call leaves out or names filled in, a destructured one
    /// taken apart, the surplus packed for a slurpy.
    /// `computes_with_capture`: what a `|c` holds need only be the arguments'
    /// values ([`crate::light_closure_shape::LightClosureShape::computes_with_capture`]). `Some(None)` when the
    /// arguments are that already; `None` when the general binder has to
    /// answer.
    // Cost: O(1) for a plain signature and call; else as `of`, `fill`, `parts`
    // and `slurp`.
    pub(super) fn lay_out(
        interp: &mut Interpreter,
        code: &CompiledCode,
        param_syms: &crate::value::ParamNameSyms,
        (start, end): (usize, usize),
        (slip, arg_sources_idx): (bool, Option<u32>),
        computes_with_capture: bool,
    ) -> Option<Option<Self>> {
        if let Some(slurpy) = param_syms
            .light_slurpy_params
            .as_ref()
            .filter(|slurpy| slurpy.capture)
        {
            return if computes_with_capture && !slip {
                Self::capture_values(slurpy, &interp.stack[start..end])
            } else {
                interp.capture_light_args(slurpy, code, (start, end), (slip, arg_sources_idx))
            }
            .map(Some);
        }
        let args = &interp.stack[start..end];
        let spread = if slip {
            Some(Self::of(code, arg_sources_idx, args)?)
        } else if let Some(fill) = &param_syms.light_fill_params {
            Some(Self::fill(fill, code, arg_sources_idx, args)?)
        } else {
            None
        };
        if let Some(parts) = &param_syms.light_parts_params {
            return Self::parts(parts, spread.as_deref().unwrap_or(args)).map(Some);
        }
        if let Some(slurpy) = &param_syms.light_slurpy_params {
            // What the call instruction knows of its arguments' containers;
            // nothing has made another call since it set it.
            let bare = interp.dispatch.call_site_bare_args.positional;
            let args = match spread {
                Some(spread) => spread,
                None => Self::Items(args.to_vec()),
            };
            return Self::slurp(interp, slurpy, &args, bare).map(Some);
        }
        Some(spread)
    }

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
    /// of `params`: the arguments, then the items of each it takes apart.
    /// `None` when the general binder has to answer: an argument that is no
    /// list of exactly that many items (an error, or a value with a `.Capture`
    /// of its own), one not read yet, or an item that is no plain value: a
    /// container, or a Pair (a named part).
    // Cost: O(a + p), a = arguments, p = parts.
    pub(super) fn parts(
        params: &crate::param_parts_shape::LightPartsParams,
        args: &[Value],
    ) -> Option<Self> {
        if args.len() != params.args.len() {
            return None;
        }
        let mut slots = vec![Value::NIL; params.params.len()];
        for (part, arg) in params.args.iter().zip(args) {
            match &part.parts {
                Some(parts) => take_apart(params, part.slot, parts, arg, &mut slots)?,
                None => slots[part.slot?] = arg.clone(),
            }
        }
        Some(Self::Items(slots))
    }

    /// Lay `args`, the arguments of a call that names none, out in the slots
    /// of `params`: what the fixed parameters leave packed into one fresh
    /// Array, as [`Interpreter::bind_array_slurpy`] packs it for a sub. `None`
    /// when the general binder has to answer: a missing argument, a surplus
    /// one no `*@x` takes, a Pair, or a list that takes code to read. `bare`
    /// is the call site's `BareArgs::positional`.
    // Cost: O(a + e), a = arguments, e = elements of the array arguments.
    pub(super) fn slurp(
        interp: &mut Interpreter,
        params: &crate::param_slurpy_shape::LightSlurpyParams,
        args: &[Value],
        bare: bool,
    ) -> Option<Self> {
        let (fixed, surplus) = args.split_at_checked(params.fixed)?;
        if surplus
            .iter()
            .any(|arg| !params.list || arg.unwrap_varref().is_string_pair_value())
            || !(if params.onearg {
                super::vm_method_array_slurpy::onearg_slurpy_args_light(surplus)
            } else {
                super::vm_method_array_slurpy::array_slurpy_args_light(0, surplus)
            })
        {
            return None;
        }
        let mut slots = Vec::with_capacity(params.params.len());
        slots.extend_from_slice(fixed);
        if params.list {
            let bare = bare
                && params.exposed
                && crate::runtime::callback_containers::all_bare_scalars(args);
            slots.push(if params.onearg {
                interp.bind_onearg_slurpy(surplus)
            } else {
                interp.bind_array_slurpy(surplus, bare)
            });
        }
        if params.hash {
            slots.push(Value::hash_bare_values(crate::value::ValueMap::default()));
        }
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

/// Put the elements of `whole` into the slots of `parts`, and `whole` itself,
/// a value nothing reads, into `slot`; `None` when the general binder has to
/// answer.
// Cost: O(p + e), p = the parts, nested ones included, e = the elements.
fn take_apart(
    params: &crate::param_parts_shape::LightPartsParams,
    slot: Option<usize>,
    parts: &[crate::param_parts_shape::LightPart],
    whole: &Value,
    slots: &mut [Value],
) -> Option<()> {
    let whole = whole.unwrap_varref();
    if whole.holds_unread_list() {
        return None;
    }
    let whole = whole.deref_container().into_descalarized();
    if parts.iter().any(|part| part.key.is_some()) {
        take_named(params, parts, &whole, slots)?;
        if let Some(slot) = slot {
            // Nothing reads it.
            slots[slot] = Value::truth(true);
        }
        return Some(());
    }
    let (items, kind) = whole.as_array()?;
    if items.len() != parts.len() || kind == crate::value::ArrayKind::Lazy {
        return None;
    }
    // A Pair among the elements is a named argument of the whole's Capture.
    for (part, item) in parts.iter().zip(items.iter()) {
        if let Some(nested) = &part.parts {
            take_apart(params, part.slot, nested, item, slots)?;
            continue;
        }
        put_part(params, part.slot?, item, slots)?;
    }
    if let Some(slot) = slot {
        slots[slot] = whole.clone();
    }
    Some(())
}

/// Put `item` into the slot `at`; `None` when the general binder has to answer.
// Cost: O(1).
fn put_part(
    params: &crate::param_parts_shape::LightPartsParams,
    at: usize,
    item: &Value,
    slots: &mut [Value],
) -> Option<()> {
    slots[at] = if params.params[at].aggregate().is_some() {
        item.deref_container().into_descalarized()
    } else if light_def_arg_is_object(item) || light_def_arg_is_plain_value(item) {
        item.clone()
    } else {
        return None;
    };
    Some(())
}

/// [`take_apart`] for named parts: the parts of a Pair, or the elements of a
/// Hash that has exactly those.
// Cost: O(p) expected, p = the parts.
fn take_named(
    params: &crate::param_parts_shape::LightPartsParams,
    parts: &[crate::param_parts_shape::LightPart],
    whole: &Value,
    slots: &mut [Value],
) -> Option<()> {
    match whole.view() {
        // Two parts of different names, so these are both of them.
        ValueView::Pair(key, value) if parts.len() == 2 => {
            take_pair(params, parts, &Value::str(key.clone()), value, slots)?;
        }
        // An element a loop hands over as a positional.
        ValueView::ValuePair(key, value) if parts.len() == 2 => {
            take_pair(params, parts, key, value, slots)?;
        }
        ValueView::Hash(map) if map.map.len() == parts.len() => {
            for part in parts {
                let item = map.map.get(part.key.as_deref()?)?.deref_container();
                put_part(params, part.slot?, &item, slots)?;
            }
        }
        _ => return None,
    }
    Some(())
}

/// The key and the value of a Pair, for the two parts of [`take_named`].
// Cost: O(1).
fn take_pair(
    params: &crate::param_parts_shape::LightPartsParams,
    parts: &[crate::param_parts_shape::LightPart],
    key: &Value,
    value: &Value,
    slots: &mut [Value],
) -> Option<()> {
    for part in parts {
        let at = part.slot?;
        match part.key.as_deref()? {
            "key" => put_part(params, at, key, slots)?,
            "value" => put_part(params, at, &value.deref_container(), slots)?,
            _ => return None,
        }
    }
    Some(())
}
