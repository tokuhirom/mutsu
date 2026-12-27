//! Runs of quiet ops of a compiled body (ADR-22739, #23196).
//!
//! Most ops of a body only move values: they load a constant, an argument or
//! a captured variable, read an element of a list, or compute on integers.
//! [`Interpreter::spec_one_op`] answers those one at a time through a `Step`,
//! which costs more than the ops do. [`Interpreter::spec_quiet_run`] runs as
//! many of them as follow each other in one loop, on the same stack, and
//! hands the first op it does not answer back to the executor.
//!
//! No op here runs user code, stores anything outside the operand stack or
//! ends the body, and each leaves the stack untouched unless it is done. So
//! the executor finds the state it would have reached by itself.

use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp};
use super::vm_spec_exec::{SpecRun, SpecStack, spec_upvalue};
use super::vm_spec_list_elem::{immutable_items, plain_item};
use super::vm_spec_ops::DivOp;
use super::*;

/// `a op b` (`+ - *`) on two `Int`s that fit a machine word, as does the
/// result.
// Cost: O(1).
#[inline]
fn int_arith(op: u8, a: &Value, b: &Value) -> Option<Value> {
    let (a, b) = (a.as_int()?, b.as_int()?);
    let r = match op {
        b'+' => a.checked_add(b),
        b'-' => a.checked_sub(b),
        b'*' => a.checked_mul(b),
        _ => None,
    };
    r.map(Value::int)
}

impl Interpreter {
    /// Run the quiet ops of `run`'s body from `pc` on. The index of the first
    /// op that is not one of them, or whose operands are not what it takes
    /// here: nothing of that op has run.
    // Cost: O(n), n = the ops run.
    // Out of line: a recursive call through the executor must not carry this
    // loop's frame.
    #[inline(never)]
    pub(super) fn spec_quiet_run(
        &self,
        run: &SpecRun<'_>,
        mut pc: usize,
        stack: &mut SpecStack,
        locals: &[Value; MAX_SPEC_LOCALS],
    ) -> usize {
        while let Some(next) = self.spec_quiet_op(run, pc, stack, locals) {
            pc = next;
        }
        pc
    }

    /// Op `pc`, when it is a quiet one: the op to go on with.
    // Cost: O(1).
    #[inline(always)]
    fn spec_quiet_op(
        &self,
        run: &SpecRun<'_>,
        pc: usize,
        stack: &mut SpecStack,
        locals: &[Value; MAX_SPEC_LOCALS],
    ) -> Option<usize> {
        let ops = &run.spec.ops;
        match *ops.get(pc)? {
            SOp::Const(idx) => stack.push(run.body.constants.get(idx as usize)?.clone())?,
            SOp::Param(i) if run.target.closure => {
                let arg = run.args.get(usize::from(i))?;
                // `$A[4]`: the list is read where the argument is.
                if let Some([SOp::Const(at), SOp::ListElem]) = ops.get(pc + 1..pc + 3)
                    && let Some(at) = run.body.constants.get(*at as usize)
                    && let Some(item) = self.immutable_list_item(arg, at)
                {
                    stack.push(item)?;
                    return Some(pc + 3);
                }
                stack.push(arg.clone())?;
            }
            SOp::Upvalue(i) => stack.push(spec_upvalue(run, i)?)?,
            SOp::LocalGet(k) => stack.push(locals.get(usize::from(k))?.clone())?,
            SOp::ListElem => {
                let item = self.immutable_list_item(stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(item)?;
            }
            op @ (SOp::IndexUpvalue { .. } | SOp::KeyUpvalue { .. }) => {
                self.spec_upvalue_index(run, op, stack, locals)?;
            }
            SOp::Arith(sym) => {
                let r = int_arith(sym, stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(r)?;
            }
            SOp::Divide(op @ (DivOp::IntDiv | DivOp::IntMod)) => {
                let r = super::vm_spec_exec_arith::divide(op, stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(r)?;
            }
            // An `Int` is neither a container nor an item of one.
            SOp::Decont | SOp::DecontResult | SOp::Unscalar | SOp::PosArg => {
                stack.peek(0)?.as_int()?;
            }
            SOp::Nop => {}
            SOp::Jump(to) => return Some(usize::from(to)),
            _ => return None,
        }
        Some(pc + 1)
    }

    /// Element `index` of the immutable List `list`, as [`SOp::ListElem`]
    /// reads it.
    // Cost: O(1).
    #[inline]
    pub(super) fn immutable_list_item(&self, list: &Value, index: &Value) -> Option<Value> {
        let i = usize::try_from(index.as_int()?).ok()?;
        let items = immutable_items(list)?;
        let item = items.get(i).filter(|v| plain_item(v))?;
        (!self.list_subscript_is_users(list)).then(|| item.clone())
    }
}
