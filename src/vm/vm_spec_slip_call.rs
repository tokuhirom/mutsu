//! `&!f(|@args)` in a compiled body (ADR-22739): the private code attribute
//! called with the elements of an Array, as Math::NIntegrate evaluates its
//! integrand at each point.
//!
//! The body keeps the bytecode's steps, so that a frame can go on from any
//! of them: `SlipArgCells` (nothing, for a callee that binds no container),
//! `MakeSlip`, and the `CallOnCodeVar` that takes the Slip
//! (`spec_call_attr_code`, which spreads it for a leaf closure).

use super::vm_spec_body_shape::arg_sources_inert;
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_ops::SOp;
use super::*;

/// Whether `op` calls a private code attribute of `self` (`&!f(...)`), or one
/// of the plain `&f` parameters among `params` (`f(...)`,
/// `vm_spec_param_code`).
// Cost: O(n), n = the name's length.
pub(super) fn is_attr_code_call(
    body: &CompiledCode,
    op: Option<&OpCode>,
    params: &[crate::ast::ParamDef],
) -> bool {
    let Some(OpCode::CallOnCodeVar {
        name_idx,
        upvalue: None,
        local_slot,
        ..
    }) = op
    else {
        return false;
    };
    if let Some(slot) = local_slot {
        return super::vm_spec_param_code::is_code_param(body, *slot, params);
    }
    crate::vm::vm_value_helpers::const_str(body, *name_idx)
        .strip_prefix('!')
        .is_some_and(|attr| !attr.is_empty() && !crate::qualified::is_qualified_str(attr))
}

/// The op of the call that takes the Slip the `MakeSlip` at `slip` makes as
/// its last argument, when that is a call of a private code attribute.
// Cost: O(1).
fn call_of_slip(
    body: &CompiledCode,
    slip: usize,
    params: &[crate::ast::ParamDef],
) -> Option<usize> {
    let mut at = slip + 1;
    for skipped in [
        |op: &OpCode| matches!(op, OpCode::FatalizeCallResult),
        |op: &OpCode| matches!(op, OpCode::LexImportCall { .. }),
    ] {
        at += usize::from(body.ops.get(at).is_some_and(skipped));
    }
    is_attr_code_call(body, body.ops.get(at), params).then_some(at)
}

/// The first call after body op `at` of the private code attribute `name_idx`
/// names. An argument may call the same attribute itself; every such call
/// reads one callee, so any of them stands for the marker's.
// Cost: O(n), n = the body's ops, once per compiled body.
fn call_of_attr_code(
    body: &CompiledCode,
    at: usize,
    name_idx: u32,
    params: &[crate::ast::ParamDef],
) -> Option<usize> {
    let name = body.const_sym(name_idx);
    (at + 1..body.ops.len()).find(|&i| {
        let op = body.ops.get(i);
        matches!(op, Some(OpCode::CallOnCodeVar { name_idx, .. }) if body.const_sym(*name_idx) == name)
            && is_attr_code_call(body, op, params)
    })
}

/// The check that the callee of the marker at body op `at` takes the marked
/// argument by value, when that callee is a private code attribute or one of
/// the code parameters among `params`.
// Cost: O(n), n = the body's ops, once per compiled body.
pub(super) fn attr_code_arg(
    body: &CompiledCode,
    at: usize,
    callee: &crate::opcode::RwArgCallee,
    params: &[crate::ast::ParamDef],
) -> Option<SOp> {
    let crate::opcode::RwArgCallee::CodeVar {
        name_idx,
        upvalue: None,
        ..
    } = callee
    else {
        return None;
    };
    Some(SOp::AttrCodeArg {
        mark: u16::try_from(at).ok()?,
        call: u16::try_from(call_of_attr_code(body, at, *name_idx, params)?).ok()?,
    })
}

/// The compiled form of body op `at` when it is a step of `&!f(|@args)`, or
/// the import probe in front of any `&!f(...)`; `f` may be a parameter
/// (`is_attr_code_call`).
// Cost: O(1).
pub(super) fn slip_call_op(
    body: &CompiledCode,
    at: usize,
    params: &[crate::ast::ParamDef],
) -> Option<SOp> {
    match body.ops.get(at)? {
        OpCode::SlipArgCells(slip)
            if slip.depth == 0 && matches!(body.ops.get(at + 1), Some(OpCode::MakeSlip)) =>
        {
            let call = call_of_slip(body, at + 1, params)?;
            Some(SOp::SlipCallee(u16::try_from(call).ok()?))
        }
        // `&!f(self.a, $!b)`: an argument the callee could bind as a container.
        OpCode::MarkRwArgRefContextCallee(mark) => attr_code_arg(body, at, &mark.callee, params),
        OpCode::MakeSlip => call_of_slip(body, at, params).map(|_| SOp::SlipArg),
        // No import binds a name that starts with `!`.
        OpCode::LexImportCall { .. } if is_attr_code_call(body, body.ops.get(at + 1), &[]) => {
            Some(SOp::Nop)
        }
        _ => None,
    }
}

impl Interpreter {
    /// The code attribute that the `CallOnCodeVar` at body op `at` calls.
    /// `None` when it is no Sub, or has a parameter bound to the caller's
    /// variable (`is rw`, `is raw`, `\x`): that one writes back into the
    /// frame's locals, which a compiled body does not have.
    // Cost: O(p), p = parameters, plus O(m) as `spec_attr_code_read` when the
    // memo does not serve.
    pub(super) fn spec_attr_code_callee(&self, run: &SpecRun<'_>, at: u16) -> Option<Value> {
        let Some(OpCode::CallOnCodeVar {
            name_idx,
            arg_sources_idx,
            local_slot,
            ..
        }) = run.body.ops.get(usize::from(at))
        else {
            return None;
        };
        let callable = match local_slot {
            Some(slot) => Self::spec_code_param(run, *slot)?,
            None if let Some(v) = Self::spec_attr_code_memo_read(run, at) => v,
            None => {
                let attr = crate::vm::vm_value_helpers::const_str(run.body, *name_idx)
                    .strip_prefix('!')?;
                self.spec_attr_code_read(run, at, Symbol::intern(attr))?
            }
        };
        let inner = crate::value::peel_mixins(&callable).0;
        let ValueView::Sub(sub) = inner.view() else {
            return None;
        };
        let binds_variable = sub.param_defs.iter().any(|pd| {
            !pd.named && (pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        });
        // A block that writes `$_`, or a candidate that binds its parameter so,
        // reaches the variable the argument names.
        let written = arg_sources_idx.is_some_and(|i| !arg_sources_inert(run.body, i))
            && (super::vm_call_func_ops::dispatcher_candidates(&sub).is_some()
                || crate::runtime::callback_containers::hyper_callback_takes_containers(&inner));
        (!binds_variable && !written).then_some(callable)
    }

    /// The marker at body op `mark` of an argument of the attribute call at
    /// body op `call`: nothing to do when the callee takes that argument by
    /// value. `None` leaves a callee that asks for its container, and one
    /// that is not a plain Sub, to the frame.
    // Cost: O(p), p = the callee's parameters, plus the read of the attribute.
    pub(super) fn spec_attr_code_arg(
        &mut self,
        run: &SpecRun<'_>,
        mark: u16,
        call: u16,
    ) -> Option<()> {
        let mark = match run.body.ops.get(usize::from(mark))? {
            OpCode::MarkRwArgRefContextCallee(mark) => mark,
            OpCode::IndexArgRef(m) => &m.mark,
            _ => return None,
        };
        let callee = self.spec_attr_code_callee(run, call)?;
        // A block that writes `$_` stores into the element, which has no name
        // for `spec_attr_code_callee` to see.
        if !matches!(callee.view(), ValueView::Sub(_))
            || crate::runtime::callback_containers::hyper_callback_takes_containers(&callee)
        {
            return None;
        }
        let positional = crate::runtime::rw_arg_container::accessor_positional(mark.positional);
        (!self.code_value_takes_container_at(&callee, usize::try_from(positional).ok()?))
            .then_some(())
    }

    /// `|@args`: the top value, an Array or List that is its elements and
    /// nothing more, becomes the Slip of them. `None` leaves any other
    /// operand to the frame.
    // Cost: O(n), n = elements.
    #[inline(never)]
    pub(super) fn spec_slip_arg(stack: &mut SpecStack) -> Option<()> {
        let list = stack.peek(0)?.clone().into_deref().into_descalarized();
        stack.set_top(Self::plain_array_slip(&list)?)
    }
}
