//! The places `.assuming` leaves open, and what it refuses: more values than
//! the code takes.

use super::Interpreter;
use super::methods_signature_candidates::{
    collect_named_param_keys, has_named_slurpy_param, signature_positional_count,
};
use crate::ast::ParamDef;
use crate::value::signature::{SigParam, extract_sig_info};
use crate::value::{RuntimeError, SubData, Value, ValueView};
use std::collections::{HashMap, HashSet};

/// How many of the first assumed positionals of `data` a `*` leaves to the
/// call: one for each parameter that takes a single value. What a slurpy or a
/// capture collects stands as it is given, a `*` too. A dispatcher, whose
/// candidates have the parameters, leaves any.
// Cost: O(p), p = parameters.
fn places_to_leave_open(data: &SubData) -> usize {
    if !data.param_defs.is_empty() {
        return single_value_places(&data.param_defs);
    }
    data.params
        .iter()
        .filter(|name| !name.starts_with(':'))
        .position(|name| name == "@_")
        .unwrap_or(usize::MAX)
}

/// How many positional arguments bind to a parameter of their own before a
/// slurpy or a capture takes the rest; `usize::MAX` when none does. A capture
/// with a sub-signature is as many places as that has.
// Cost: O(p), p = parameters, those of the sub-signature included.
fn single_value_places(params: &[ParamDef]) -> usize {
    let mut places: usize = 0;
    for param in params.iter().filter(|param| !param.named) {
        if param.is_capture_subsignature() {
            let inner = param.sub_signature.as_deref().map_or(0, single_value_places);
            return places.saturating_add(inner);
        }
        if param.is_variadic() {
            return places;
        }
        places += 1;
    }
    usize::MAX
}

/// For each assumed positional of `data`, whether it is a `*` that leaves its
/// parameter to the call.
// Cost: O(a + p), a = assumed positionals, p = parameters.
pub(super) fn left_open(data: &SubData) -> Vec<bool> {
    let limit = places_to_leave_open(data);
    let is_open = |(place, value): (usize, &Value)| {
        place < limit && value.with_deref(|value| matches!(value.view(), ValueView::Whatever))
    };
    data.assumed_positional.iter().enumerate().map(is_open).collect()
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
        if is_multi_dispatch {
            return None;
        }
        let info = extract_sig_info(&self.sub_signature_value(data))?;
        let room = signature_positional_count(&info);
        if room.is_some_and(|room| usize::try_from(room).is_ok_and(|room| positionals > room)) {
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
