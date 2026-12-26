//! The S3 guards of a specialized body (ADR-22739 D3) past the S2 set, and
//! its calls of a code value (`$!test($a, $b)`).
//!
//! Each guard answers from state the body was compiled under and that only a
//! rare program change moves: a type that starts to itemize its parameters,
//! the first method that binds a positional to its caller's container, a
//! bare word whose memo no longer holds. A guard that fails bails (or stops
//! the run past an effect) and the body's own op runs on a frame.

use super::vm_spec_body::SOp;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;

impl Interpreter {
    /// Run the guard `op` (`RoCell`, `NoRwBind`, `NoAttrRw`, `BareWord`, `Defined`) on
    /// `stack`; `None` when it does not hold, with the stack untouched.
    // Cost: O(1) (`RoCell`'s answer is memoized per registry generation).
    pub(super) fn spec_guard(
        &mut self,
        body: &CompiledCode,
        op: SOp,
        stack: &mut SpecStack,
    ) -> Option<()> {
        match op {
            SOp::RoCell(t) => {
                // The parameter's value stays bare unless its type itemizes.
                if self.user_param_type_itemizes(crate::vm::vm_value_helpers::const_str(body, t)) {
                    return None;
                }
            }
            SOp::NoRwBind(at) => {
                // A callee that binds the caller's container needs the frame's
                // container request.
                let OpCode::MarkRwArgRefContextCallee(mark) = body.ops.get(usize::from(at))? else {
                    return None;
                };
                let positional =
                    crate::runtime::rw_arg_container::accessor_positional(mark.positional);
                if self.spec_method_binds_arg(body, mark, (positional, 0), stack)? {
                    return None;
                }
            }
            // The request a `NoRwBind` guard upstream would have refused;
            // with none, the plain value stays (`exec_resolve_attr_rw_candidate_op`).
            SOp::NoAttrRw => {
                if self.accessor_ref().get() {
                    return None;
                }
            }
            SOp::BareWord(idx) => {
                let v = self.bare_word_memo_answer(body, idx)?;
                if !matches!(v.view(), ValueView::Package(_)) {
                    return None;
                }
                stack.push(v)?;
            }
            SOp::Defined => {
                // (An `is rw` attribute reads as its Scalar.)
                let v = stack.peek(0)?.deref_container();
                let answer = self.spec_is_defined(&v)?;
                stack.set_top(Value::truth(answer))?;
            }
            _ => return None,
        }
        Some(())
    }

    /// Whether `v` is defined; `None` when user code answers it.
    // Cost: O(1) expected.
    pub(super) fn spec_is_defined(&mut self, v: &Value) -> Option<bool> {
        match spec_defined(v) {
            Some(answer) => Some(answer),
            None => self.spec_object_defined(v),
        }
    }

    /// `.defined` of a plain object, or of a user class's type object, whose
    /// class has no `defined` of its own.
    // Cost: O(1) expected (memoized probes).
    fn spec_object_defined(&mut self, v: &Value) -> Option<bool> {
        let (class, answer) = match v.plain_instance_class() {
            Some(class) => (class, true),
            None => match v.view() {
                ValueView::Package(class) if self.types.is_lean_nominal_class(class.as_str()) => {
                    (class, false)
                }
                _ => return None,
            },
        };
        (class.as_str() != "Failure"
            && !self.types.find_method_on(class)
            && !self.has_user_method_memo(class, crate::sym!("defined")))
        .then_some(answer)
    }

    /// `target`'s generated accessor through the accessor-lane entry the
    /// body's memo `memo` of `memos` holds for `target`'s layout, as the lane
    /// reads it (`accessor_lane_read`); `None` on a memo miss or a value the
    /// lane leaves to the full call.
    // Cost: O(1).
    pub(super) fn spec_accessor_any(
        &self,
        memos: &[std::sync::atomic::AtomicU64],
        memo: u16,
        target: &Value,
    ) -> Option<Value> {
        let crate::value::InstancePeek { attributes, .. } = target.as_instance()?;
        let layout_id = attributes.peek(|map| map.layout().map(|l| l.id()))?;
        let word = memos
            .get(usize::from(memo))?
            .load(std::sync::atomic::Ordering::Relaxed);
        if word == 0 || (word >> 32) as u32 != layout_id {
            return None;
        }
        self.accessor_lane_read(target, layout_id, word as u32)
    }

    /// `args` key as `keys`, the site plan's argument keys, as the site's
    /// own replay compares them (`run_method_site_ic_plan`): each plain
    /// value by its type, else the plain lane's full keying.
    // Cost: O(a), a = arguments.
    pub(super) fn spec_call_args_keyed(&mut self, args: &[Value], keys: &[Symbol]) -> bool {
        if args.len() == keys.len()
            && args.iter().zip(keys).all(|(arg, key)| {
                super::vm_method_site_ic::site_ic_simple_arg_key(arg) == Some(*key)
            })
        {
            return true;
        }
        if args
            .iter()
            .any(|a| a.is_varref() || a.needs_hllize_for_binding())
        {
            return false;
        }
        let mut scratch = std::mem::take(&mut self.caches.plain_method_lane_scratch);
        scratch.clear();
        let same = self.plain_lane_arg_keys_into(args, &mut scratch) && scratch == keys;
        scratch.clear();
        self.caches.plain_method_lane_scratch = scratch;
        same
    }

    /// The plan of the plain-method lane for a call of `method` on an
    /// instance of `class` (its type object with `type_object`) with `args`,
    /// under the gates the lane's early form asks
    /// (`try_plain_method_early_lane`), or the one a compiled body filed for
    /// the same call (`spec_call_plan_resolved`); `None` when there is none
    /// for these argument keys.
    // Cost: O(a) to key the arguments, a = arguments.
    pub(super) fn spec_call_plan_by_keys(
        &mut self,
        class: Symbol,
        method: Symbol,
        args: &[Value],
        type_object: bool,
    ) -> Option<std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>> {
        if self.caches.plain_method_lane.is_empty()
            // (The plan is replayed: `spec_call_plan_resolved`.)
            || !self.method_site_ic_gates_clear_for_replay()
            || if type_object {
                super::vm_call_method_plain_lane::early_lane_method_excluded(method.as_str())
            } else {
                super::vm_call_method_plain_lane::spec_instance_method_excluded(method.as_str())
            }
            || crate::sym_in!(
                method,
                "AT-KEY" | "EXISTS-KEY" | "DELETE-KEY" | "ASSIGN-KEY" | "BIND-KEY"
            )
            || self.types.method_wrapped_on(class, method)
            || args
                .iter()
                .any(|a| a.is_varref() || a.needs_hllize_for_binding())
        {
            return None;
        }
        self.refresh_method_caches_for_generation();
        let mut keys = std::mem::take(&mut self.caches.plain_method_lane_scratch);
        keys.clear();
        let plan = if self.plain_lane_arg_keys_into(args, &mut keys) {
            if type_object {
                keys.push(super::vm_method_call_plan::type_object_marker());
            }
            let mut key = (class, method, keys);
            if !self.caches.plain_method_lane.contains(&key) {
                key.2.push(super::vm_spec_call_resolve::spec_args_marker());
            }
            let plan = self.method_call_plan_lookup(&key).flatten();
            keys = key.2;
            plan
        } else {
            None
        };
        keys.clear();
        self.caches.plain_method_lane_scratch = keys;
        Self::pick_method_call_plan(&plan?, args)
    }

    /// The positional argument `arg` (parameter `i`, the invocant not
    /// counted) as the lean frame binds it (`itemize_method_param`): a list
    /// or array in its read-only Scalar. `None` for an aggregate or
    /// sigilless parameter, or a value the frame binds otherwise.
    // Cost: O(p), p = parameters; one Scalar allocation for a list.
    pub(super) fn spec_param_bound(
        &self,
        def: &crate::runtime::MethodDef,
        i: u16,
        arg: &Value,
    ) -> Option<Value> {
        if !matches!(
            arg.view(),
            ValueView::Array(
                _,
                crate::value::ArrayKind::List
                    | crate::value::ArrayKind::Array
                    | crate::value::ArrayKind::ItemList
                    | crate::value::ArrayKind::ItemArray
            )
        ) {
            return None;
        }
        let inv = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
        let idx = usize::from(i) + inv;
        let pd = def.param_defs.get(idx)?;
        if pd.sigilless
            || pd.slurpy
            || pd.named
            || crate::opcode::FastParamCheck::light_aggregate_sigil(pd).is_some()
        {
            return None;
        }
        Some(self.itemize_method_param(def, idx, arg.clone()))
    }

    /// The `CallOnValue` at body op `at` with `arity` bare arguments, as the
    /// op itself makes it (`exec_call_on_value_op`) on the interpreter's
    /// stack. `None` before the callee ran.
    // Cost: O(a) beyond the callee, a = arguments.
    pub(super) fn spec_call_value(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity): (u16, u8),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let bare_args = matches!(
            run.body.ops.get(usize::from(at)),
            Some(OpCode::CallOnValue {
                bare_args: true,
                ..
            })
        );
        let n = usize::from(arity);
        // A parkable task root saves the calling frame's chain: only a
        // frame has one. A pending writeback belongs to a frame too.
        if !self.async_state.task_park.active.is_empty()
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || !matches!(stack.peek(n)?.view(), ValueView::Sub(_))
            || stack.top(n)?.iter().any(|a| a.is_any_pair_value())
        {
            return None;
        }
        // A small pure closure runs frameless, before any store commits.
        #[cfg(feature = "jit")]
        if let Some(v) = self.try_spec_leaf_closure(stack.peek(n)?, stack.top(n)?) {
            stack.truncate(stack.len - n - 1);
            stack.push(v)?;
            return Some(Step::Next);
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let args = stack.pop_n(n)?;
        let target = stack.pop()?;
        self.sync_source_line(run.body, usize::from(at));
        self.set_pending_callsite_line(None);
        let base = self.stack.len();
        self.stack.push(target);
        self.stack.extend(args);
        let empty_fns = CompiledFns::default();
        let fns = run.fns.unwrap_or(&empty_fns);
        let r = self.exec_call_on_value_op(run.body, u32::from(arity), None, bare_args, fns);
        if let Err(e) = r {
            self.stack.truncate(base);
            return Some(Step::Err(e));
        }
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.truncate(base);
        stack.push(v)?;
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return Some(Step::Drain);
        }
        Some(Step::Next)
    }

    /// The frame's gate (`rw_arg_callee_binds_container`) for an argument of
    /// a method call: behind the per-name filter, whether a candidate along
    /// the invocant's MRO binds the argument `mark` describes to its caller's
    /// container. `positional` is the question's operand (an accessor's
    /// differs from an element's, `accessor_positional`); `above` counts the stack values the running op has over the
    /// one the frame's gate expects on top. `None` when `mark` names no method
    /// or the stack holds no invocant.
    // Cost: O(1) for a name no container-binding method has; one MRO walk
    // otherwise.
    pub(super) fn spec_method_binds_arg(
        &mut self,
        body: &CompiledCode,
        mark: &crate::opcode::RwArgCalleeMark,
        (positional, above): (u32, usize),
        stack: &SpecStack,
    ) -> Option<bool> {
        let crate::opcode::RwArgCallee::Method { name_idx } = mark.callee else {
            return None;
        };
        let name = body.const_sym(name_idx);
        if !self
            .types
            .registry()
            .container_binding_method_names
            .contains(&name)
        {
            return Some(false);
        }
        let under = usize::try_from(mark.stack_offset).ok()? + 1 + above;
        let invocant = stack.peek(under)?.clone();
        let positional = usize::try_from(positional).ok()?;
        Some(self.method_binds_container_at(&invocant, name, positional))
    }
}

/// `.defined` of `v` when its kind alone answers it: a code object, a plain
/// value or `Nil`, and a core type object (no user class can add a
/// `defined` to one). `None` for anything else.
// Cost: O(1).
fn spec_defined(v: &Value) -> Option<bool> {
    match v.view() {
        ValueView::Sub(_)
        | ValueView::Int(_)
        | ValueView::Num(_)
        | ValueView::Str(_)
        | ValueView::Bool(_)
        | ValueView::Hash(_)
        | ValueView::Array(..) => Some(true),
        ValueView::Nil => Some(false),
        ValueView::Package(name)
            if crate::sym_in!(
                name,
                "Any"
                    | "Mu"
                    | "Callable"
                    | "Code"
                    | "Block"
                    | "Sub"
                    | "Int"
                    | "Str"
                    | "Num"
                    | "WhateverCode"
                    | "Whatever"
            ) =>
        {
            Some(false)
        }
        _ => None,
    }
}
