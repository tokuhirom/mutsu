//! `f(...)` in the compiled body of `sub g(&f, ...)` (ADR-23196): the code
//! object a plain `&f` parameter holds, called as the frame's own
//! `CallOnCodeVar` calls the parameter's slot.
//!
//! A `&f` parameter is never assigned, so the body reads the argument itself.
//! The call shares the steps of a private code attribute's (`&!f(...)`,
//! `vm_spec_slip_call`), a small pure closure included; only where the callee
//! comes from and how the ordinary call is made differ.

use super::vm_call_func_ops::{CodeVarBinding, CodeVarSite};
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_ops::SOp;
use super::*;
use crate::ast::ParamDef;

/// Whether local `slot` of `body` is the plain positional `&f` among `params`
/// that takes the argument of the same index.
// Cost: O(n), n = the name's length.
pub(super) fn is_code_param(body: &CompiledCode, slot: u32, params: &[ParamDef]) -> bool {
    let slot = slot as usize;
    params.get(slot).is_some_and(|pd| {
        crate::opcode::FastParamCheck::is_plain_code(pd)
            && body.locals.get(slot).is_some_and(|name| *name == pd.name)
    })
}

/// The compiled form of body op `at` when it reads a code parameter as a
/// value (`h(&f)`).
// Cost: O(n), n = the name's length.
pub(super) fn code_param_op(body: &CompiledCode, at: usize, params: &[ParamDef]) -> Option<SOp> {
    match body.ops.get(at)? {
        OpCode::GetCodeVarLocal { slot, .. } if is_code_param(body, *slot, params) => {
            Some(SOp::CodeParam(u16::try_from(*slot).ok()?))
        }
        _ => None,
    }
}

impl Interpreter {
    /// The code object that the parameter in `slot` holds. `None` leaves an
    /// argument list shifted by a named argument, a callee that dispatches
    /// among candidates (one may bind the caller's variable) and one with
    /// primed arguments to the frame.
    // Cost: O(s), s = the parameters up to `slot`.
    pub(super) fn spec_code_param(run: &SpecRun<'_>, slot: u32) -> Option<Value> {
        let args = run.args.get(..=slot as usize)?;
        if args.iter().any(Value::is_string_pair_value) {
            return None;
        }
        let callee = args.last()?.clone().into_deref();
        let ValueView::Sub(data) = callee.view() else {
            return None;
        };
        let plain = data.assumed_positional.is_empty()
            && data.assumed_named.is_empty()
            && !data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates());
        plain.then_some(callee)
    }

    /// The call of `callee`, a code parameter's value, with `args` that the
    /// `CallOnCodeVar` at body op `at` makes, after the body's stores were
    /// committed. Its value goes on `stack`.
    // Cost: O(a) plus the callee's body, a = arguments.
    pub(super) fn spec_call_code_param(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        (callee, args): (Value, Vec<Value>),
        stack: &mut SpecStack,
    ) -> Option<Step> {
        let ip = usize::from(at);
        let Some(OpCode::CallOnCodeVar {
            name_idx,
            arity,
            arg_sources_idx,
            bare_args,
            static_arg_types,
            ..
        }) = run.body.ops.get(ip)
        else {
            return None;
        };
        self.sync_source_line(run.body, ip);
        let base = self.stack.len();
        self.stack.extend(args);
        let empty_fns = CompiledFns::default();
        let done = self
            .exec_call_on_code_var_op(
                run.body,
                *name_idx,
                *arity,
                *arg_sources_idx,
                CodeVarSite {
                    bare_args: *bare_args,
                    static_arg_types: *static_arg_types,
                },
                CodeVarBinding::Held(callee),
                run.fns.unwrap_or(&empty_fns),
            )
            .map(|()| self.stack.pop().unwrap_or(Value::NIL));
        self.stack.truncate(base);
        self.spec_sub_done(done, stack)
    }
}
