//! Variables given to a `\x` of a call with named arguments, on the named
//! light call path.
//!
//! That path has no caller code, so it cannot promote a caller's variable
//! itself. The call site does it first ([`Interpreter::bind_named_term_args`]):
//! the argument's `WrapVarRef` tag is replaced by the shared cell the
//! positional-light path would bind (`vm_call_light_sigilless.rs`), and the
//! light bind takes a bare cell for a `\x` as that parameter's container. A tag
//! still there when the bind runs belongs to a site that does not do this, and
//! the general binder takes the call.

use super::vm_call_light_sigilless::{LightSigillessBind, light_sigilless_cell_ok};
use super::*;
use crate::ast::ParamDef;
use crate::opcode::NamedArgsSpec;

/// Whether `arg` is a container the named light bind gives a `\x` as it is.
// Cost: O(1), as `light_sigilless_cell_ok`.
pub(super) fn is_term_cell(arg: &Value) -> bool {
    arg.is_container_ref() && light_sigilless_cell_ok(arg)
}

/// Whether the named light bind takes `arg` for a `\x` without the call site's
/// help: a value, an aggregate or a container.
// Cost: as `light_term_value_arg`.
pub(super) fn is_bound_term_arg(arg: &Value) -> bool {
    super::vm_call_light_sigilless::light_term_value_arg(arg) || is_term_cell(arg)
}

/// The position of the argument each `\x` of `cf` takes, with the parameter.
// Cost: O(a * s + p) to exhaust, a = arguments, s = the spec's entries, p =
// parameters.
fn term_args<'a>(
    cf: &'a CompiledFunction,
    args: &'a [Value],
    spec: Option<&'a NamedArgsSpec>,
) -> impl Iterator<Item = (usize, &'a ParamDef)> {
    let positionals = (0..args.len()).filter(move |&pos| {
        !spec.is_some_and(|s| s.entries.iter().any(|e| e.pos as usize == pos))
            && !matches!(args[pos].unwrap_varref().view(), ValueView::Pair(..))
            && !Interpreter::is_callsite_line_marker(&args[pos])
    });
    positionals
        .zip(cf.param_defs.iter().filter(|pd| !pd.named))
        .take_while(|(_, pd)| !pd.slurpy && !pd.double_slurpy && !pd.onearg)
        .filter(|(_, pd)| pd.sigilless)
}

impl Interpreter {
    /// How the `\x` parameter `pd` of `cf` binds the tagged variable `arg`.
    /// `None` for what the general binder has to do, the topic's plain value
    /// among it (its write-back is the positional path's).
    // Cost: as `light_container_bind`.
    fn named_term_variable_bind(
        &self,
        cf: &CompiledFunction,
        pd: &ParamDef,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
    ) -> Option<LightSigillessBind> {
        caller_code?;
        self.light_container_bind(pd, arg, caller_code, &cf.code)
            .filter(|bind| *bind != LightSigillessBind::TopicValue)
    }

    /// Whether a call from `caller_code` can give `arg` to the `\x` parameter
    /// `pd` of `cf` on the named light path, once
    /// [`Self::bind_named_term_args`] has run.
    // Cost: as `light_container_bind`.
    pub(super) fn named_term_arg_admitted(
        &self,
        cf: &CompiledFunction,
        pd: &ParamDef,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
    ) -> bool {
        is_bound_term_arg(arg)
            || (arg.is_varref()
                && (self.relayed_aggregate_term(arg, caller_code).is_some()
                    || self
                        .named_term_variable_bind(cf, pd, arg, caller_code)
                        .is_some()))
    }

    /// `arg`, a term of the calling frame that stands for an `@`/`%` variable of
    /// an outer one, as a tag of that variable: the next `\x` stands for it
    /// too.
    // Cost: O(1) for another argument; else O(h), h = alias hops.
    fn relayed_aggregate_term(
        &self,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
    ) -> Option<Value> {
        caller_code?;
        if !self.lexicals.sigilless_alias_seen {
            return None;
        }
        let (name, value, None) = arg.as_varref()? else {
            return None;
        };
        if name
            .as_str()
            .starts_with(['@', '%', '&', '$', '!', '.', '*', '?', '^', ':'])
        {
            return None;
        }
        let root = Symbol::intern(&self.resolve_sigilless_alias_source_name(name.as_str()));
        if !root.as_str().starts_with(['@', '%']) {
            return None;
        }
        let relayed = Value::varref(root, value.clone(), None);
        is_bound_term_arg(&relayed).then_some(relayed)
    }

    /// Replace each variable among `args` that a `\x` of `cf` takes by what
    /// the parameter binds: its shared cell, or the value of one that has no
    /// Scalar. The caller's frame is current, and the call was admitted with
    /// the same `caller_code`.
    // Cost: O(1) for a routine without a `\x`; else as `term_args`, plus one
    // cell promotion per variable.
    #[inline]
    pub(super) fn bind_named_term_args(
        &mut self,
        cf: &CompiledFunction,
        args: &mut [Value],
        spec: Option<&NamedArgsSpec>,
        caller_code: Option<&CompiledCode>,
    ) {
        if cf.has_raw_positional_param {
            self.bind_named_term_variables(cf, args, spec, caller_code);
        }
    }

    /// The work of [`Self::bind_named_term_args`].
    // Cost: as `term_args`, plus one cell promotion per variable.
    #[inline(never)]
    fn bind_named_term_variables(
        &mut self,
        cf: &CompiledFunction,
        args: &mut [Value],
        spec: Option<&NamedArgsSpec>,
        caller_code: Option<&CompiledCode>,
    ) {
        let mut bound = Vec::new();
        let mut relayed = Vec::new();
        for (pos, pd) in term_args(cf, args, spec) {
            if !args[pos].is_varref() || is_bound_term_arg(&args[pos]) {
                continue;
            }
            if let Some(tag) = self.relayed_aggregate_term(&args[pos], caller_code) {
                relayed.push((pos, tag));
            } else if let Some(bind) =
                self.named_term_variable_bind(cf, pd, &args[pos], caller_code)
            {
                bound.push((pos, bind));
            }
        }
        for (pos, tag) in relayed {
            args[pos] = tag;
        }
        for (pos, bind) in bound {
            let arg = std::mem::replace(&mut args[pos], Value::NIL);
            args[pos] = self.light_sigilless_binding(arg, bind, caller_code);
        }
    }
}
