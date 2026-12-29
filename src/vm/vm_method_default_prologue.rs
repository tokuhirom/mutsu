//! Non-constant parameter defaults on the method fast binder (#18320,
//! ADR-15737 D1).
//!
//! The fast binder (`call_compiled_method_fast_in_unit`) binds every
//! parameter before the method frame exists, so it could only bind a default
//! that is a shareable constant (`CompiledFunction::const_fill_for_param`,
//! `NamedFast::fill`). Any other default -- `:$type = self.package`,
//! `$n = $!size` -- sent the whole call to the general binder, at two to three
//! times the cost of the fast one.
//!
//! Rakudo evaluates a default as part of the callee's signature binding,
//! inside the callee frame. This module gives the fast binder the same shape:
//! the binder leaves an omitted parameter with a precompiled default (ADR-0133)
//! *deferred*, finishes the frame, and the **default prologue** runs the
//! deferred defaults in parameter order right before the body, with the
//! general binder's own per-default steps (`eval_param_default`'s parameter
//! shadow and topic save, the default type check and coercion of
//! `checked_default_param_value`, the scalar itemization, `is copy`'s own
//! container).
//!
//! What the prologue cannot reproduce is the binder's *progress*: when the
//! general binder evaluates the default of parameter `i`, parameters after
//! `i` are not bound yet, so a name the default reads that a later parameter
//! declares resolves outside the signature. In the prologue every parameter
//! is already bound, so a default that names a later parameter (or reads
//! names by string through `EVAL`) is not deferred: such a method keeps the
//! general binder ([`default_prologue_safety`]).

use super::*;
use crate::ast::ParamDef;
use crate::vm::vm_method_frame_plan::LocalInit;

/// One omitted parameter whose default the prologue evaluates.
pub(crate) struct DeferredDefault {
    /// Index into the method's `param_defs`.
    pub(crate) param_idx: usize,
    /// The name the binder bound the parameter under.
    pub(crate) sym: Symbol,
}

pub(crate) use crate::opcode::default_prologue_scan::default_prologue_safety;

impl Interpreter {
    /// Run the defaults the fast binder deferred (`deferred`, in parameter
    /// order) inside the method frame, and bind each result where the binder
    /// left a placeholder: every local slot planned for the parameter and the
    /// frame env, where the binder put every parameter by name for this
    /// purpose.
    // Cost: O(d * (p + l)), d = deferred defaults, p = parameters, l = locals,
    // plus running each default (a precompiled chunk).
    pub(crate) fn run_method_default_prologue(
        &mut self,
        method_def: &crate::runtime::MethodDef,
        owner_sym: Symbol,
        cc: &CompiledCode,
        deferred: &[DeferredDefault],
    ) -> Result<(), RuntimeError> {
        for d in deferred {
            let pd = &method_def.param_defs[d.param_idx];
            let Some(default_expr) = pd.default.as_ref() else {
                continue;
            };
            let aggregate = crate::opcode::FastParamCheck::defaulted_aggregate_sigil(pd).is_some()
                || crate::opcode::FastParamCheck::plain_named_sigil(pd)
                    .is_some_and(|sigil| sigil != '&');
            // A constant the fast binder could not fill (its constraint is
            // not one `const_fill_for_param` checks: `Capture:D $p = \()`)
            // binds as itself; anything else runs its precompiled chunk,
            // and an `@`/`%` parameter's makes a container for each call.
            let constant = if aggregate {
                None
            } else {
                crate::opcode::CompiledFunction::constant_default_value(default_expr)
            };
            let value = match constant {
                Some(value) => value,
                None => {
                    crate::vm::vm_stats::record_param_default_prologue();
                    match self.take_matched_default(pd, true) {
                        Some(value) => value,
                        None => self.eval_deferred_default(pd, default_expr, cc)?,
                    }
                }
            };
            let value = self.checked_method_default(method_def, owner_sym, d.param_idx, value)?;
            // An omitted `is raw` parameter whose default is a plain value has
            // no container to store into.
            if pd.binds_default_container() && !crate::runtime::types::is_default_container(&value)
            {
                self.lexicals
                    .mark_readonly_sym_with(d.sym, crate::ast::ReadonlyKind::Immutable);
            }
            let value = if aggregate {
                self.default_aggregate_value(&pd.name, d.sym, value)
            } else if !pd.traits.iter().any(|t| t == "copy") {
                value
            } else if pd.name.starts_with(['@', '%']) {
                self.param_container_copy(&pd.name, value)?
            } else {
                value.detach_shared_container()
            };
            let value = self.itemize_plain_scalar_param(pd, value);
            let plan = method_def.frame_plan(owner_sym, cc);
            for (slot, init) in plan.locals.iter().enumerate() {
                if matches!(init, LocalInit::Param(idx) if *idx as usize == d.param_idx) {
                    self.locals[slot] = value.clone();
                }
            }
            if self.env().contains_key_sym(d.sym) {
                self.env_mut().insert_sym(d.sym, value);
            }
        }
        Ok(())
    }
}

/// Whether `args` carries a named argument for the named parameter `pd`
/// (by the key the fast binder matches it with).
// Cost: O(a), a = arguments.
pub(crate) fn named_param_supplied(pd: &ParamDef, args: &[Value]) -> bool {
    let Some(key) = crate::vm::vm_named_param_keys::named_param_key(pd) else {
        return false;
    };
    args.iter().any(|a| {
        let a = a.unwrap_varref();
        a.is_string_pair_value() && matches!(a.view(), ValueView::Pair(k, _) if k.as_str() == key)
    })
}
