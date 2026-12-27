//! Elements of a List in a compiled body (ADR-22739, #23196): the reads a
//! functional `reduce` step makes of its accumulator.
//!
//! `-> $A, $j { $A[4], rotl($A[0] + (BEGIN [...])[$j div 16](|$A[1..3]), 5) }`
//! returns a new List of what it read from the old one. This module compiles
//! the element that goes on as it is stored (`$A[4]` in a list that is
//! returned), `|$A[1..3]` as the argument of a code value, and the value of a
//! `BEGIN` that has already run.
//!
//! An immutable List is all of it: nothing writes to its elements, so a read
//! needs no guard against another thread. Any other target, and every element
//! that is a container, is the frame's.

use super::vm_spec_body::SOp;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::opcode::RwArgCallee;
use crate::runtime::once_store::OnceKey;

/// The small non-negative `Int` constant that body op `at` loads.
// Cost: O(1).
fn bound_const(body: &CompiledCode, at: usize) -> Option<usize> {
    let Some(OpCode::LoadConst(c)) = body.ops.get(at) else {
        return None;
    };
    usize::try_from(body.constants.get(*c as usize)?.as_int()?).ok()
}

/// `|$A[1..3]` as the only argument of a code value, from the op that loads
/// the range's first bound: the elements it selects, and the ops it covers.
// Cost: O(1).
fn span_slip(body: &CompiledCode, at: usize) -> Option<(SOp, usize)> {
    let (from, last) = (bound_const(body, at)?, bound_const(body, at + 1)?);
    let [
        OpCode::MakeRange,
        OpCode::IndexInvocantRef {
            is_positional: true,
            vivify: false,
            cell: false,
            ..
        },
        OpCode::SlipArgCells(slip),
        OpCode::MakeSlip,
        call,
    ] = body.ops.get(at + 2..at + 7)?
    else {
        return None;
    };
    if from > last || slip.depth != 0 || !matches!(slip.mark.callee, RwArgCallee::Code) {
        return None;
    }
    call_spread(call)?;
    let op = SOp::SpanSlip {
        from: u16::try_from(from).ok()?,
        to: u16::try_from(last.checked_add(1)?).ok()?,
    };
    Some((op, 6))
}

/// Whether `op` calls a code value with one argument that call syntax may
/// spread.
// Cost: O(1).
fn call_spread(op: &OpCode) -> Option<()> {
    matches!(
        op,
        OpCode::CallOnValue {
            arity: 1,
            arg_sources_idx: Some(_),
            bare_args: false,
        }
    )
    .then_some(())
}

/// The compiled op of body op `at` and the number of body ops it covers, for
/// the ops of this module. `region`: the body is a running loop of a frame.
// Cost: O(1).
pub(super) fn list_elem_op(body: &CompiledCode, at: usize, region: bool) -> Option<(SOp, usize)> {
    let at16 = u16::try_from(at).ok()?;
    match body.ops.get(at)? {
        OpCode::LoadConst(_) => span_slip(body, at),
        OpCode::IndexAutovivifyLazyTerminal {
            is_positional: true,
            raw_list_elem: true,
        } => Some((SOp::ListElem, 1)),
        // The call that `SpanSlip` made the argument of.
        op @ OpCode::CallOnValue { .. }
            if at >= 6 && span_slip(body, at - 6).is_some() && call_spread(op).is_some() =>
        {
            Some((SOp::CallSpread(at16), 1))
        }
        // (A frame that is a module's mainline may replay or record it.)
        OpCode::BeginOnceExpr { body_end, .. } if !region => Some((
            SOp::BeginValue(at16),
            (*body_end as usize).checked_sub(at).filter(|w| *w > 0)?,
        )),
        _ => None,
    }
}

/// `v` can stand for the element it was read from: no container, no hole.
// Cost: O(1).
pub(super) fn plain_item(v: &Value) -> bool {
    !v.is_container_ref() && !v.is_nil() && !matches!(v.view(), ValueView::Scalar(_))
}

/// The elements of the immutable List `list`, when it holds them all itself.
// Cost: O(1).
#[inline]
pub(super) fn immutable_items(
    list: &Value,
) -> Option<crate::value::RefGuard<'_, crate::gc::Gc<crate::value::ArrayData>>> {
    let ValueView::Array(items, kind) = list.view() else {
        return None;
    };
    (kind.is_immutable_list()
        && items.lazy_tail.is_none()
        && !items.has_native_backing()
        && !crate::value::shaped_array::is_shaped_array(list))
    .then_some(items)
}

/// The elements `from..to` of the immutable List `list`, when it has them all
/// and they are plain.
// Cost: O(k), k = the elements selected.
fn list_span(list: &Value, from: usize, to: usize) -> Option<Vec<Value>> {
    let items = immutable_items(list)?;
    let span = items.get(from..to)?;
    span.iter().all(plain_item).then(|| span.to_vec())
}

impl Interpreter {
    /// A user `postcircumfix:<[ ]>` may answer for the List `list`.
    // Cost: O(1).
    pub(super) fn list_subscript_is_users(&self, list: &Value) -> bool {
        self.dispatch.skip_postcircumfix_overload
            || self.user_subscript_routine_may_answer(true)
                && self.plain_list_skips_user_subscript(list) != Some(true)
    }

    /// `op`, one of this module's. `None` before it did anything.
    // Cost: O(1) for `ListElem` and `BeginValue`; O(k) for `SpanSlip`, k = the
    // elements selected; the callee's for `CallSpread`.
    #[inline(never)]
    pub(super) fn spec_list_elem(
        &mut self,
        run: &SpecRun<'_>,
        op: SOp,
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        match op {
            SOp::ListElem => {
                let item = self.immutable_list_item(stack.peek(1)?, stack.peek(0)?)?;
                stack.pop()?;
                stack.set_top(item)?;
            }
            SOp::SpanSlip { from, to } => self.spec_span_slip((from, to), stack)?,
            SOp::BeginValue(at) => stack.push(self.spec_begin_value(run, at)?)?,
            SOp::CallSpread(at) => return self.spec_call_spread(run, at, stack, stores, effected),
            _ => return None,
        }
        Some(Step::Next)
    }

    /// `SpanSlip`: the List on top of `stack` becomes the Slip of its elements
    /// `from..to`.
    // Cost: O(k), k = the elements selected.
    pub(super) fn spec_span_slip(
        &self,
        (from, to): (u16, u16),
        stack: &mut SpecStack,
    ) -> Option<()> {
        let list = stack.peek(0)?;
        if self.list_subscript_is_users(list) {
            return None;
        }
        let items = list_span(list, usize::from(from), usize::from(to))?;
        // (A Pair among them binds by position, which the frame sees to.)
        if items.iter().any(Value::is_any_pair_value) {
            return None;
        }
        stack.set_top(Value::slip(items))
    }

    /// The value of the `BEGIN` at body op `at`, once it has run.
    // Cost: O(1).
    pub(super) fn spec_begin_value(&self, run: &SpecRun<'_>, at: u16) -> Option<Value> {
        let Some(OpCode::BeginOnceExpr { site_id, .. }) = run.body.ops.get(usize::from(at)) else {
            return None;
        };
        self.control.once_store().fired(OnceKey::Begin(*site_id))
    }

    /// The `CallOnValue` at body op `at` on the Slip on top of `stack`, whose
    /// elements are its arguments. `None` before the callee ran.
    // Cost: O(a) beyond the callee, a = arguments.
    fn spec_call_spread(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let Some(OpCode::CallOnValue {
            arg_sources_idx,
            bare_args,
            ..
        }) = run.body.ops.get(usize::from(at))
        else {
            return None;
        };
        let [callee, slip] = stack.top(2)? else {
            return None;
        };
        // As `spec_call_value`: these need the calling frame.
        if !self.async_state.task_park.active.is_empty()
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return None;
        }
        // A body that only computes on machine integers runs frameless, before
        // any store commits.
        #[cfg(feature = "jit")]
        if let Some(v) = self.try_int_leaf_spread(callee, slip) {
            stack.pop()?;
            stack.set_top(v)?;
            return Some(Step::Next);
        }
        let ValueView::Sub(sub) = callee.view() else {
            return None;
        };
        if !matches!(slip.view(), ValueView::Slip(_)) || sub.param_defs.iter().any(binds_container)
        {
            return None;
        }
        let callee = callee.clone();
        let site = (at, *arg_sources_idx, *bare_args);
        // The callee lies under its argument.
        let slip = slip.clone();
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        stack.pop_n(2)?;
        self.spec_call_code(run, site, (callee, vec![slip]), stack)
    }

    /// The call of `callee` with `args` that the op at body op `at` makes
    /// (`exec_call_on_value_op`, with the op's argument sources), after the
    /// body's stores were committed. Its value goes on `stack`.
    // Cost: O(a) plus the callee's body, a = arguments.
    pub(super) fn spec_call_code(
        &mut self,
        run: &SpecRun<'_>,
        (at, arg_sources_idx, bare_args): (u16, Option<u32>, bool),
        (callee, args): (Value, Vec<Value>),
        stack: &mut SpecStack,
    ) -> Option<Step> {
        self.sync_source_line(run.body, usize::from(at));
        self.set_pending_callsite_line(None);
        let base = self.stack.len();
        let arity = u32::try_from(args.len()).ok()?;
        self.stack.push(callee);
        self.stack.extend(args);
        let empty_fns = CompiledFns::default();
        let fns = run.fns.unwrap_or(&empty_fns);
        let done = self
            .exec_call_on_value_op(
                (run.body, usize::from(at)),
                arity,
                arg_sources_idx,
                bare_args,
                fns,
            )
            .map(|()| self.stack.pop().unwrap_or(Value::NIL));
        self.stack.truncate(base);
        self.spec_sub_done(done, stack)
    }
}

/// Parameter `pd` binds its caller's container, which a compiled body does not
/// pass.
// Cost: O(t), t = traits.
fn binds_container(pd: &crate::ast::ParamDef) -> bool {
    !pd.named && (pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
}
