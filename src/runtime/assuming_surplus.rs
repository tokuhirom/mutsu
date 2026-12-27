//! The places `.assuming` leaves open, and what it refuses: more values than
//! the code takes.

use super::Interpreter;
use super::methods_signature_candidates::{
    collect_named_param_keys, has_named_slurpy_param, signature_positional_count,
};
use crate::value::signature::{SigParam, extract_sig_info};
use crate::value::{RuntimeError, SubData, Value, ValueView};
use std::collections::{HashMap, HashSet};

/// Whether an assumed positional (`*`, or an infinite number) leaves its
/// parameter to the call.
// Cost: O(1).
pub(super) fn is_assumed_placeholder(value: &Value) -> bool {
    value.with_deref(|value| match value.view() {
        ValueView::Whatever => true,
        ValueView::Num(number) => number.is_infinite(),
        ValueView::Rat(_, denominator) => denominator == 0,
        _ => false,
    })
}

/// The indexes of the parameters that `assumed` leaves to the call.
// Cost: O(a), a = assumed positionals.
pub(super) fn open_assumed_places(assumed: &[Value]) -> Vec<usize> {
    let mut open = Vec::new();
    for (place, value) in assumed.iter().enumerate() {
        if is_assumed_placeholder(value) {
            open.push(place);
        }
    }
    open
}

/// Whether `param` takes any named argument: `*%h`, or a capture.
// Cost: O(1).
fn takes_any_named(param: &SigParam) -> bool {
    param.is_capture || (param.slurpy && param.sigil == '%')
}

impl Interpreter {
    /// The error for `code.assuming(...)` given more `positionals`, or other
    /// `named` arguments, than the signature of `data` takes. A multi
    /// dispatcher takes anything: its candidates decide at the call.
    // Cost: O(p + n log n), p = parameters, n = named arguments.
    pub(super) fn assumed_surplus(
        &self,
        data: &SubData,
        positionals: usize,
        named: &HashMap<String, Value>,
    ) -> Option<RuntimeError> {
        let is_multi_dispatch = [
            "__mutsu_multi_dispatch_name",
            "__mutsu_multi_dispatch_candidates",
            "__mutsu_routine_name",
        ]
        .iter()
        .any(|key| data.env.contains_key(key));
        let info = extract_sig_info(&self.sub_signature_value(data))?;
        let room = signature_positional_count(&info);
        if !is_multi_dispatch
            && room.is_some_and(|room| usize::try_from(room).is_ok_and(|room| positionals > room))
        {
            return Some(RuntimeError::new("Too many positionals"));
        }
        if has_named_slurpy_param(&data.param_defs) || info.params.iter().any(takes_any_named) {
            return None;
        }
        let mut known: HashSet<String> = HashSet::new();
        collect_named_param_keys(&data.param_defs, &mut known);
        known.extend(info.params.iter().filter(|p| p.named).map(|p| p.name.clone()));
        let mut unexpected: Vec<&str> = named
            .keys()
            .filter(|name| !known.contains(*name))
            .map(String::as_str)
            .collect();
        if unexpected.is_empty() {
            return None;
        }
        unexpected.sort_unstable();
        Some(RuntimeError::new(format!(
            "Unexpected {}",
            unexpected.join(" ")
        )))
    }
}
