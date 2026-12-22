//! A cached multi winner run on the TRIR tier (#22600).
//!
//! `try_multi_light_call` finds a multi call's winner from the argument type
//! keys and binds it through the positional light bind, after pushing a
//! multi-dispatch frame and a samewith context. An `only` sub with the same
//! body runs on the TRIR tier instead, at about half the cost. The winner
//! takes that tier too. The two frames are pushed around it as the light
//! bind pushes them, unless nothing can read them:
//!
//! - only `callsame`/`nextsame`/`callwith`/`nextwith`/`nextcallee`/`lastcall`
//!   and `samewith` read them (from the body or from any routine it calls,
//!   as on rakudo), and the process-global latch
//!   (`samewith_context_possible`) says no compiled code has named any of
//!   them; the latch is monotonic, so code compiled later re-enables the
//!   frames for every later call;
//! - the winner's body names no `EVAL`, whose code is compiled while the
//!   body runs and could name one of them then.
//!
//! `MUTSU_MULTI_TRIR=off` turns this off.

use super::*;

/// Whether a cached multi winner may run on the TRIR tier.
// Cost: O(1) after the first call.
#[inline]
fn multi_trir_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        !matches!(std::env::var("MUTSU_MULTI_TRIR").ok().as_deref(), Some(v)
            if v == "0" || v.eq_ignore_ascii_case("off"))
    })
}

/// Whether `cf`'s body names `EVAL` or `EVALFILE` in its constant pool.
// Cost: O(c), c = constants of the body.
fn body_names_eval(cf: &CompiledFunction) -> bool {
    cf.code.constants.iter().any(|c| {
        matches!(c.view(), ValueView::Str(s) if s.starts_with("EVAL"))
    })
}

impl Interpreter {
    /// Run the cached winner `cf` of a multi call on the TRIR tier, with its
    /// arguments (`args`) on top of the stack and no callsite-line
    /// marker among them. The multi-dispatch frame and the samewith context
    /// are pushed around it unless nothing can read them. `None` leaves the
    /// stack and the dispatch state as they were, for the light bind.
    // Cost: O(a + c) checks plus the TRIR body.
    pub(super) fn try_multi_winner_trir(
        &mut self,
        code: &CompiledCode,
        cf: &CompiledFunction,
        compiled_fns: &CompiledFns,
        (name, name_sym): (&str, crate::symbol::Symbol),
        args: &[Value],
        (def, site): (&crate::ast::FunctionDef, &crate::runtime::call_site::CallSite),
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
        let frames = crate::opcode::samewith_context_possible() || body_names_eval(cf);
        let pushed_dispatch = frames
            && loan_env!(
                self,
                push_multi_dispatch_frame_with_winner_sym(name, name_sym, args, Some(def), site)
            );
        if frames {
            self.dispatch.push_samewith_context(name, None, None);
        }
        let result = self.try_call_multi_winner_trir(cf, start, Some(code), compiled_fns);
        if frames {
            self.dispatch.pop_samewith_context();
        }
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }
        result
    }
}
