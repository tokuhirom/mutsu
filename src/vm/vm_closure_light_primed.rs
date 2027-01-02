//! Light calls of a code value that `.assuming` primed (`vm_closure_light_call`).
//!
//! A primed routine runs the body of the one it was made from, with its primers
//! in front of the call's own arguments. The general call merges the two lists
//! through a map of the named ones and rebuilds the argument sources; for plain
//! positional primers the merged list is known at once, and the body runs on
//! the same light frame as for a call that wrote them all.

use super::*;
use crate::value::{SubData, ValueView};

/// `args` with the positional primers of `data` in place, as
/// `merge_assumed_args` lays them out: each `*` takes the next argument, the
/// rest follow. `None` when a primer is named or a container, or a `*` is left
/// over.
// Cost: O(a + p), a = arguments, p = primers.
pub(super) fn with_primers(data: &SubData, args: &[Value]) -> Option<Vec<Value>> {
    if !data.assumed_named.is_empty() {
        return None;
    }
    let mut own = args.iter();
    let mut merged = Vec::with_capacity(data.assumed_positional.len() + args.len());
    for primer in &data.assumed_positional {
        if primer.is_container_ref() || primer.is_varref() || primer.is_proxy_value() {
            return None;
        }
        merged.push(match primer.view() {
            ValueView::Whatever => own.next()?.clone(),
            _ => primer.clone(),
        });
    }
    merged.extend(own.cloned());
    Some(merged)
}

impl Interpreter {
    /// The light call of the primed `data` with the arguments `range` of the
    /// stack, of which the call site names a variable when `sources_any`.
    /// `None` with nothing changed when it does not qualify.
    // Cost: O(a + p) plus `try_call_closure_light`'s, a = arguments, p =
    // primers.
    pub(super) fn try_primed_closure_light(
        &mut self,
        data: &crate::gc::Gc<SubData>,
        cc: &CompiledCode,
        range: std::ops::Range<usize>,
        sources_any: bool,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        // One argument may have been given the body's topic twin, which is
        // for a call of that one argument.
        let own = data.compiled_code.as_deref()?;
        if !std::ptr::eq(own, cc) {
            return None;
        }
        // Which arguments a slurpy, a capture or a sub-signature takes is laid
        // out by the site of the call.
        let params = data.param_name_syms();
        if params.light_slurpy_params.is_some() || params.light_parts_params.is_some() {
            return None;
        }
        let args = with_primers(data, self.stack.get(range)?)?;
        self.call_closure_light_with(data, cc, &args, compiled_fns, (sources_any, false, true))
    }
}
