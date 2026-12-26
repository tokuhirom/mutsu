//! `&!f(|@args)` in a compiled body (ADR-22739): the private code attribute
//! called with the elements of an Array, as Math::NIntegrate evaluates its
//! integrand at each point.
//!
//! The body keeps the bytecode's steps, so that a frame can go on from any
//! of them: `SlipArgCells` (nothing, for a callee that binds no container),
//! `MakeSlip`, and the `CallOnCodeVar` that takes the Slip
//! (`spec_call_attr_code`, which spreads it for a leaf closure).

use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_ops::SOp;
use super::*;

/// Whether `op` calls a private code attribute of `self` (`&!f(...)`).
// Cost: O(n), n = the name's length.
pub(super) fn is_attr_code_call(body: &CompiledCode, op: Option<&OpCode>) -> bool {
    let Some(OpCode::CallOnCodeVar {
        name_idx,
        upvalue: None,
        local_slot: None,
        ..
    }) = op
    else {
        return false;
    };
    crate::vm::vm_value_helpers::const_str(body, *name_idx)
        .strip_prefix('!')
        .is_some_and(|attr| !attr.is_empty() && !crate::qualified::is_qualified_str(attr))
}

/// The op of the call that takes the Slip the `MakeSlip` at `slip` makes as
/// its last argument, when that is a call of a private code attribute.
// Cost: O(1).
fn call_of_slip(body: &CompiledCode, slip: usize) -> Option<usize> {
    let mut at = slip + 1;
    for skipped in [
        |op: &OpCode| matches!(op, OpCode::FatalizeCallResult),
        |op: &OpCode| matches!(op, OpCode::LexImportCall { .. }),
    ] {
        at += usize::from(body.ops.get(at).is_some_and(skipped));
    }
    is_attr_code_call(body, body.ops.get(at)).then_some(at)
}

/// The compiled form of body op `at` when it is a step of `&!f(|@args)`, or
/// the import probe in front of any `&!f(...)`.
// Cost: O(1).
pub(super) fn slip_call_op(body: &CompiledCode, at: usize) -> Option<SOp> {
    match body.ops.get(at)? {
        OpCode::SlipArgCells(slip)
            if slip.depth == 0 && matches!(body.ops.get(at + 1), Some(OpCode::MakeSlip)) =>
        {
            let call = call_of_slip(body, at + 1)?;
            Some(SOp::SlipCallee(u16::try_from(call).ok()?))
        }
        OpCode::MakeSlip => call_of_slip(body, at).map(|_| SOp::SlipArg),
        // No import binds a name that starts with `!`.
        OpCode::LexImportCall { .. } if is_attr_code_call(body, body.ops.get(at + 1)) => {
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
        let Some(OpCode::CallOnCodeVar { name_idx, .. }) = run.body.ops.get(usize::from(at)) else {
            return None;
        };
        let callable = match Self::spec_attr_code_memo_read(run, at) {
            Some(v) => v,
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
        (!binds_variable).then_some(callable)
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
