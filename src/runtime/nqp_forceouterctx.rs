//! `nqp::forceouterctx($do, $ctx)`: re-point a code object's outer at the
//! frame `$ctx` captured, in place (ADR-11504 §2.1 option A, ADR-21159).
//!
//! Rakudo rewrites the code object's outer, so every holder of the routine
//! reads the new frame's lexicals. mutsu's code objects are immutable values
//! that share one routine cell (ADR-11827), whose wrap chain every call route
//! already honours; so the op builds the routine re-pointed at the frame and
//! binds it as the routine's `$!do` body, the mechanism
//! `nqp::bindattr($code, Code, '$!do', $body)` uses.
//!
//! Unlike rakudo, a context that is not a frame of the code's static outer is
//! refused with a catchable error instead of corrupting the next call
//! (docs/rakudo-divergences.md).

use super::*;
use crate::value::{SubData, ValueView};

/// `data` with every free variable its body reads taken from `ctx_env` where
/// the frame holds it: the captured env keeps its own metadata and capture
/// flags, only the free names are overwritten, and an upvalue becomes the
/// frame's cell when the frame holds one (a plain value is read by name).
// Cost: O(f + u), f = free names of the body, u = its upvalues.
fn repointed(data: &SubData, ctx_env: &Env) -> SubData {
    let mut out = data.clone();
    let Some(code) = data
        .compiled_code
        .as_ref()
        .or_else(|| data.compiled_routine.as_ref().map(|r| &r.code))
    else {
        return out;
    };
    for &sym in code.free_var_syms.iter().chain(code.upvalue_syms.iter()) {
        if let Some(v) = ctx_env.get_sym(sym) {
            out.env.insert_sym(sym, v.clone());
        }
    }
    for (slot, &sym) in out.upvalues.iter_mut().zip(code.upvalue_syms.iter()) {
        if let Some(v) = ctx_env.get_sym(sym) {
            *slot = matches!(v.view(), ValueView::ContainerRef(_)).then(|| v.clone());
        }
    }
    out
}

impl Interpreter {
    /// `nqp::forceouterctx($do, $ctx)`: from now on every call of `$do`'s
    /// routine reads its free variables from the frame `$ctx` captured.
    /// Answers `$do`.
    // Cost: O(f + u + w), f = free names of the body, u = its upvalues,
    // w = entries of the routine's wrap chain.
    pub(crate) fn nqp_forceouterctx(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let code = args.first().cloned().unwrap_or(Value::NIL);
        let ctx = args.get(1).cloned().unwrap_or(Value::NIL);
        let unwrapped = Self::unwrap_callable_mixin(code.clone());
        // Like rakudo, only a code ref -- a `$!do` -- is accepted, not the
        // `Code` object that holds it.
        let ValueView::Sub(data) = unwrapped.view() else {
            return Err(RuntimeError::new("forceouterctx needs a code ref"));
        };
        if !crate::runtime::code_do_attr::is_direct(&data) {
            return Err(RuntimeError::new("forceouterctx needs a code ref"));
        }
        let owner = crate::runtime::code_do_attr::do_owner(&data).unwrap_or(unwrapped.clone());
        let owner_unwrapped = Self::unwrap_callable_mixin(owner.clone());
        let ValueView::Sub(owner_data) = owner_unwrapped.view() else {
            return Err(RuntimeError::new(
                "forceouterctx needs a code ref",
            ));
        };
        let Some(ctx_env) = self.nqp_ctx_env(&ctx).cloned() else {
            return Err(RuntimeError::new(
                "nqp::forceouterctx requires a context (nqp::ctx)",
            ));
        };
        let static_outer = crate::runtime::nqp_static_outer::sub_static_info(&owner_data)
            .and_then(|info| info.outer.as_ref().map(|outer| outer.id));
        if static_outer.is_none() || static_outer != self.nqp_ctx_static_id(&ctx) {
            return Err(RuntimeError::new(
                "nqp::forceouterctx: the context is not a frame of the code's static outer",
            ));
        }
        let body = Value::sub_value(crate::gc::Gc::new(repointed(&owner_data, &ctx_env)));
        self.code_do_bind(&owner, &owner_data, &body)?;
        Ok(code)
    }
}
