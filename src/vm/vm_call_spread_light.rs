//! A call of a named routine with a `|slip` among its arguments, `f(|@a)`
//! (#17497).
//!
//! The name-keyed caches bind the arguments off the stack, one slot each, so a
//! call whose slip has yet to spread is not theirs. Once spread it is an
//! ordinary call: here the slips are spread on the stack, and the call goes on
//! as one written with the items as its arguments.

use super::vm_call_helpers::bound_proxy;
use super::*;
use crate::opcode::arg_descriptor::arg_source_entry_is_slip;

impl Interpreter {
    /// Replace the top `arity` stack values, the arguments of a call that
    /// slips, by the arguments they spread into, and answer how many those
    /// are. `None`, with the stack as it was, when the general dispatch has to
    /// spread them: the caches hold no body for the name, the body's light
    /// bind does not take these arguments, or a slip carries what only that
    /// dispatch reads (a named argument, a Junction to thread over).
    // Cost: O(a + s + p), a = arguments, s = items of the slips, p =
    // parameters, plus the probes of `light_cache_callee`.
    #[inline(never)]
    pub(super) fn spread_args_for_light_call(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Option<u32> {
        // `f(|@a) = 5` wants the container the general dispatch hands back.
        if self.in_lvalue_assignment {
            return None;
        }
        let start = self.stack.len().checked_sub(arity as usize)?;
        // The spread arguments have no descriptor, hence the `None`.
        let (cf, admitted) = match self.light_cache_callee(code, name_idx, None, compiled_fns) {
            Some((cf, ..)) => (cf, true),
            None => (self.otf_spread_callee(code, name_idx)?, false),
        };
        // What the call site knows of its arguments' containers is said of the
        // slip, not of its items.
        if super::vm_light_aggregate_params::light_slurpy_needs_bare_args(&cf) {
            return None;
        }
        let base = self.stack.len();
        if self.push_spread_args(code, &cf, arg_sources_idx, (start, base)) {
            let marker = self.stack[base..]
                .last()
                .is_some_and(Self::is_callsite_line_marker);
            let count = self.stack.len() - base;
            let takes = if cf.param_defs.is_empty() {
                admitted && count == usize::from(marker)
            } else {
                self.cached_light_args_admitted(code, &cf, base, marker)
                    && (admitted || self.otf_body_binds_light(code, name_idx, &cf, base))
            };
            if takes {
                self.stack.drain(start..base);
                return u32::try_from(count).ok();
            }
        }
        self.stack.truncate(base);
        None
    }

    /// The body compiled on the fly that the call at `code` by constant
    /// `name_idx` reaches, when only a call that slips has made it: its first
    /// plain call puts it in the light-call cache.
    // Cost: O(1), the probes.
    fn otf_spread_callee(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Arc<CompiledFunction>> {
        let name = code.const_sym(name_idx);
        if !self.name_reaches_light_caches(code, name_idx)
            || self.has_multi_candidates_cached_sym(name)
        {
            return None;
        }
        let key = (name, self.current_package_sym(), None);
        let entry = self
            .caches
            .otf_call_cache
            .get(self.caches.fn_resolve_gen, &key)?;
        Some(Arc::clone(&entry.cf))
    }

    /// Whether that body takes the arguments `stack[start..]` by the light
    /// bind, as the hit on it asks.
    // Cost: O(p + a), p = parameters, a = arguments.
    fn otf_body_binds_light(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        cf: &CompiledFunction,
        start: usize,
    ) -> bool {
        let args = &self.stack[start..];
        self.is_positional_light_call_eligible_where(
            cf,
            crate::vm::vm_value_helpers::const_str(code, name_idx),
            Self::positional_light_argc(args),
            args,
            Some(code),
            super::vm_call_eligibility::LightBindTrust::OnlyRoutine,
        )
    }

    /// Push the arguments `stack[start..end]` of a call of `cf` with their
    /// slips spread. `false` when one is not for the light bind.
    // Cost: O(a + s), a = arguments, s = items of the slips.
    fn push_spread_args(
        &mut self,
        code: &CompiledCode,
        cf: &CompiledFunction,
        arg_sources_idx: Option<u32>,
        (start, end): (usize, usize),
    ) -> bool {
        let descriptor =
            arg_sources_idx.and_then(|idx| code.constants[idx as usize].as_array_data());
        for at in start..end {
            let arg = self.stack[at].clone();
            let slips = descriptor
                .and_then(|entries| entries.get(at - start))
                .is_some_and(arg_source_entry_is_slip);
            let ValueView::Slip(items) = arg.view() else {
                if !Self::is_callsite_line_marker(&arg) && !is_light_item(&arg) {
                    return false;
                }
                self.stack.push(arg);
                continue;
            };
            if !slips {
                self.stack.push(arg.clone());
                continue;
            }
            for item in items.iter() {
                if !is_light_item(item) {
                    return false;
                }
                // An element cell reaches a parameter that aliases its
                // argument; any other takes the value.
                let item = if item.is_container_ref() && !aliases_arg(cf, self.stack.len() - end) {
                    item.deref_container()
                } else {
                    item.clone()
                };
                self.stack.push(item);
            }
        }
        true
    }
}

/// Whether `arg` is an ordinary positional: no Pair, Junction or Proxy.
// Cost: O(1).
fn is_light_item(arg: &Value) -> bool {
    !arg.unwrap_varref().is_any_pair_value()
        && !super::vm_call_autothread::arg_is_junction(arg)
        && bound_proxy(arg).is_none()
}

/// Whether the parameter of `cf` that takes the positional argument `at` binds
/// the argument's container.
// Cost: O(p), p = parameters.
fn aliases_arg(cf: &CompiledFunction, at: usize) -> bool {
    cf.param_defs
        .iter()
        .filter(|param| !param.named)
        .enumerate()
        .find(|(i, param)| *i == at || param.slurpy)
        .is_some_and(|(_, param)| {
            param.sigilless || param.traits.iter().any(|t| t == "rw" || t == "raw")
        })
}
