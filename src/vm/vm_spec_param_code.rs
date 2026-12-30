//! `f(...)` in the compiled body of `sub g(&f, ...)` or `method m(&f, ...)`
//! (ADR-23196): the code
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
use super::vm_spec_target::SpecTarget;
use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;

/// The plain positional `&f` parameters of a routine: the local slot of each,
/// and the index of the argument it takes.
#[derive(Debug, Default)]
pub(super) struct CodeParams(Box<[(u32, u16)]>);

impl CodeParams {
    /// Those of `target`, whose locals `plan` seeds. Empty for a closure,
    /// whose arguments reach the body bound, and with `running`, where the
    /// arguments of the run are a frame's variables.
    // Cost: O(l), l = locals, once per compiled body.
    pub(super) fn of(target: SpecTarget<'_>, plan: &[LocalInit], running: bool) -> Self {
        if target.closure || running {
            return Self(Box::default());
        }
        let params = &target.def.param_defs;
        let invocant = usize::from(params.iter().any(|pd| pd.is_invocant));
        Self(
            plan.iter()
                .enumerate()
                .filter_map(|(slot, init)| {
                    let LocalInit::Param(p) = init else {
                        return None;
                    };
                    let p = *p as usize;
                    crate::opcode::FastParamCheck::is_plain_code(params.get(p)?).then_some(())?;
                    let arg = p.checked_sub(invocant)?;
                    Some((u32::try_from(slot).ok()?, u16::try_from(arg).ok()?))
                })
                .collect(),
        )
    }

    /// The argument that the code parameter in local `slot` holds; `None`
    /// when that local is no code parameter.
    // Cost: O(c), c = the routine's code parameters.
    pub(super) fn arg_of(&self, slot: u32) -> Option<u16> {
        self.0.iter().find(|(s, _)| *s == slot).map(|(_, arg)| *arg)
    }
}

/// The compiled form of body op `at` when it reads a code parameter as a
/// value (`h(&f)`).
// Cost: O(c), c = the routine's code parameters.
pub(super) fn code_param_op(body: &CompiledCode, at: usize, params: &CodeParams) -> Option<SOp> {
    match body.ops.get(at)? {
        OpCode::GetCodeVarLocal { slot, .. } => params.arg_of(*slot).map(SOp::CodeParam),
        _ => None,
    }
}

impl Interpreter {
    /// The code object that is argument `arg`, held by a code parameter. `None` leaves an
    /// argument list shifted by a named argument, a callee that dispatches
    /// among candidates (one may bind the caller's variable) and one with
    /// primed arguments to the frame.
    // Cost: O(s), s = the arguments up to `arg`.
    pub(super) fn spec_code_param(run: &SpecRun<'_>, arg: u16) -> Option<Value> {
        let args = run.args.get(..=usize::from(arg))?;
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
