//! A cached multi winner run on the TRIR tier (#22600).
//!
//! `try_multi_light_call` finds a multi call's winner from the argument type
//! keys and binds it through the positional light bind, after pushing a
//! multi-dispatch frame and a samewith context. An `only` sub with the same
//! body runs on the TRIR tier instead, at about half the cost. The winner
//! takes that tier too, with the multi-dispatch frame and the samewith
//! context pushed around it exactly as the light bind pushes them: a
//! redispatch (`callsame`, `nextsame`, `samewith` and kin) can come from the
//! body or from any routine it calls, as on rakudo, and code that names one
//! can be compiled while the body runs (ADR-18580 Amendment 1, D7).
//!
//! `MUTSU_MULTI_TRIR=off` turns this off.

use super::*;

/// Whether a cached multi winner may run on the TRIR tier.
// Cost: O(1) after the first call.
#[inline]
pub(crate) fn multi_trir_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        !crate::opcode::frame_needs::full_frames()
            && !matches!(std::env::var("MUTSU_MULTI_TRIR").ok().as_deref(), Some(v)
            if v == "0" || v.eq_ignore_ascii_case("off"))
    })
}

impl Interpreter {
    /// Run the cached winner `cf` of a multi call on the TRIR tier, with its
    /// arguments (`args`) on top of the stack and no callsite-line
    /// marker among them, inside the multi-dispatch frame and the samewith
    /// context. `None` leaves the stack and the dispatch state as they were,
    /// for the light bind.
    // Cost: O(a) checks plus the frame pushes and the TRIR body.
    pub(super) fn try_multi_winner_trir(
        &mut self,
        caller_code: Option<&CompiledCode>,
        cf: &CompiledFunction,
        compiled_fns: &CompiledFns,
        (name, name_sym): (&str, crate::symbol::Symbol),
        args: &[Value],
        (def, site): (
            &crate::ast::FunctionDef,
            &crate::runtime::call_site::CallSite,
        ),
    ) -> Option<Result<Value, RuntimeError>> {
        let arity = args.len();
        if !multi_trir_enabled() || cf.multi_trir.is_none() {
            return None;
        }
        let start = self.stack.len() - arity;
        if self.stack[start..]
            .iter()
            .any(|v| v.is_junction_value() || v.is_any_pair_value())
        {
            return None;
        }
        let pushed_dispatch = loan_env!(
            self,
            push_multi_dispatch_frame_with_winner_sym(name, name_sym, args, Some(def), site)
        );
        self.dispatch.push_samewith_context(name, None, None);
        let result = self.try_call_multi_winner_trir(cf, start, caller_code, compiled_fns);
        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }
        result
    }
}
