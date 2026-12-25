//! A plain `*%o` on the named light path (#22600).
//!
//! `sub f($a, *%o)` called as `f(1, x => 2)` took the general binder, at about
//! four times the cost of the same call into a `:$x`. The light named bind
//! (`call_compiled_function_light_spec`) now collects the named arguments no
//! other parameter takes into a fresh Hash, as that binder does.
//!
//! The Hash also keeps the container of an argument the call wrote as a
//! variable (`f(:$x)`; `%o<x> = 7` then assigns `$x`). A call site that builds
//! its Pairs hands over that container already
//! (`materialize_named_args`), so the light bind stores what it is given. A
//! variable whose value alone arrived stays with the general binder, which
//! looks its container up by name (`capture_named_container`).

use super::*;
use crate::opcode::{NamedArgsSpec, NamedCallPlan};

/// Whether the named light bind of `cf` fills a `*%o`.
// Cost: O(1).
pub(super) fn has_light_named_slurpy(cf: &CompiledFunction) -> bool {
    cf.named_call_plan
        .as_deref()
        .is_some_and(|plan| plan.named_slurpy)
}

/// [`super::vm_call_eligibility::is_light_call_eligible`] for the winner of a
/// multi call. The lane that serves one has no arg-source names, so it cannot
/// tell which named arguments are variables a `*%o` would hold on to.
// Cost: as that function.
pub(super) fn multi_named_light_shape(cf: &CompiledFunction, name: &str) -> bool {
    !has_light_named_slurpy(cf)
        && super::vm_call_eligibility::is_light_call_eligible(
            cf,
            name,
            super::vm_call_eligibility::LightBindTrust::None,
        )
}

/// The named arguments of a call that no parameter but a `*%o` takes, in
/// argument order: position, key and value. The call site's line marker is no
/// argument.
// Cost: O(a * (s + p)), a = arguments, s = entries of the spec, p = parameters.
fn leftover_named<'a>(
    plan: &'a NamedCallPlan,
    args: &'a [Value],
    named_spec: Option<&'a NamedArgsSpec>,
) -> impl Iterator<Item = (usize, &'a str, &'a Value)> {
    args.iter().enumerate().filter_map(move |(pos, arg)| {
        let entry = named_spec.and_then(|s| s.entries.iter().find(|e| e.pos as usize == pos));
        let (key, value) = match entry {
            Some(entry) => (entry.key.as_str(), arg),
            None => match arg.unwrap_varref().view() {
                ValueView::Pair(key, value) => (key.as_str(), value),
                _ => return None,
            },
        };
        (key != crate::parser::TEST_CALLSITE_LINE_KEY && !plan.takes_named(key))
            .then_some((pos, key, value))
    })
}

impl Interpreter {
    /// Whether the named light bind may fill the `*%o` of `cf`, if it has one,
    /// at THIS call: what `*%o` stores for each leftover argument is the value
    /// that arrived. `arg_sources` is the call site's source names. Runs while
    /// the caller's frame is current.
    // Cost: O(1) without a `*%o`, else O(a * (s + p)) as `leftover_named`.
    pub(super) fn light_named_slurpy_args_admitted(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
        named_spec: Option<&NamedArgsSpec>,
        arg_sources: Option<&[Option<String>]>,
    ) -> bool {
        let Some(plan) = cf.named_call_plan.as_deref() else {
            return true;
        };
        if !plan.named_slurpy {
            return true;
        }
        let exposed = cf.param_defs.iter().any(|pd| pd.slurpy && pd.elems_exposed);
        // A body that may write an element out of `|%h`, or pass it on, needs
        // the element's cell (`vm_slip_hash_sources`).
        let slip_admitted = !exposed && !cf.param_defs.iter().any(|pd| pd.elems_slipped);
        leftover_named(plan, args, named_spec).all(|(pos, _, value)| {
            // The site tags a variable only where it builds the Pair.
            let untagged = named_spec.is_some_and(|s| {
                s.entries
                    .iter()
                    .any(|e| e.pos as usize == pos && (e.wrap.is_some() || e.readonly))
            });
            if untagged || value.is_varref() {
                return false;
            }
            if value.is_container_ref() {
                return true;
            }
            let Some(source) = arg_sources
                .and_then(|sources| sources.get(pos))
                .and_then(Option::as_deref)
            else {
                return true;
            };
            if crate::vm::vm_slip_hash_sources::is_slip_marker(source) {
                return slip_admitted;
            }
            // The value of a variable. One without a container is a read-only
            // element, which matters to a body that may store into it (#23305).
            if source == crate::runtime::types::BARE_NAMED_SOURCE {
                return !exposed;
            }
            source
                .split_once('=')
                .is_none_or(|(_, variable)| !exposed && !self.names_assignable_scalar(variable))
        })
    }

    /// Whether the argument source `variable` is a `$` variable with a
    /// container of its own, as `capture_container_impl` decides it: no
    /// aggregate, twigil or dynamic name, and no read-only binding.
    // Cost: O(1).
    fn names_assignable_scalar(&self, variable: &str) -> bool {
        variable != "self"
            && crate::runtime::term_names::term_spelling(variable)
                .unwrap_or(variable)
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            && !self.name_is_readonly_binding(variable)
    }
}

/// The Hash a `*%o` binds for a call [`Interpreter::light_named_slurpy_args_admitted`] let
/// through. `exposed` (`ParamDef::elems_exposed`) makes the values that are in
/// no container read-only elements, all of them when the call passes
/// `all_bare` ([`crate::runtime::types::bare_named_entries`]).
// Cost: O(a * (s + p)) as `leftover_named`.
pub(super) fn light_named_slurpy_value(
    plan: &NamedCallPlan,
    args: &[Value],
    named_spec: Option<&NamedArgsSpec>,
    exposed: bool,
    all_bare: bool,
) -> Value {
    let mut items = crate::value::ValueMap::default();
    for (_, key, value) in leftover_named(plan, args, named_spec) {
        items.insert(key.to_string(), value.clone());
    }
    if exposed {
        crate::runtime::types::bare_named_entries(&mut items, all_bare);
    }
    Value::hash_bare_values(items)
}
