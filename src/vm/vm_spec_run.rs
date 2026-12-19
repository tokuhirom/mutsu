//! Entering and running a compiled body of the specializing tier
//! (`vm_spec_body`, ADR-22739 stage S2).
//!
//! A planned method call tries its plan's compiled body after the plan's
//! method kernel and before its frame ([`Interpreter::try_planned_method_spec`],
//! called from `try_planned_method_kernel`). The body is compiled the first
//! time the call is replayed after the method's type feedback has settled
//! (`spec_profile::SETTLE_AT` entries), for that call's argument kinds.
//!
//! A run either finishes, and its value is the call's result, or *bails* and
//! changes nothing, and the call runs on its frame from the start (S2's rule:
//! no bail after an effect, `vm_spec_body`). Like a kernel, a body runs no
//! user code: accessors through the accessor lane, built-in operators on plain
//! values, and the truth of objects whose classes declare no `Bool`. So it
//! cannot throw, and no frame is missed by a backtrace, `callframe` or
//! `CALLER::`.

use super::vm_method_kernel_run::AccessorRead;
use super::vm_method_kernel_value::{self as kv, KV};
use super::vm_spec_body::{
    MAX_SPEC_BAIL_STREAK, MAX_SPEC_LOCALS, MAX_SPEC_STACK, MAX_SPEC_STORES, SOp, SpecBody,
};
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// The attribute stores a body has buffered, in body order.
/// Entries past `len` hold `Nil` (see `SpecStack`); a commit takes the live
/// ones, so only an uncommitted buffer drops any.
struct SpecStores {
    len: usize,
    items: std::mem::ManuallyDrop<[(u32, Value); MAX_SPEC_STORES]>,
}

impl Drop for SpecStores {
    // Cost: O(len).
    fn drop(&mut self) {
        let len = self.len;
        for item in self.items.iter_mut().take(len) {
            item.1 = Value::NIL;
        }
    }
}

impl SpecStores {
    // Cost: O(1).
    fn new() -> Self {
        Self {
            len: 0,
            items: std::mem::ManuallyDrop::new(std::array::from_fn(|_| (u32::MAX, Value::NIL))),
        }
    }

    /// Entry `i`, leaving `Nil` in its place.
    // Cost: O(1).
    fn take(&mut self, i: usize) -> (u32, Value) {
        let item = &mut self.items[i];
        (item.0, std::mem::replace(&mut item.1, Value::NIL))
    }

    /// The value buffered for local slot `idx`, if the body stored it.
    // Cost: O(s), s = stores so far.
    fn get(&self, idx: u32) -> Option<&Value> {
        self.items[..self.len]
            .iter()
            .rev()
            .find(|(slot, _)| *slot == idx)
            .map(|(_, v)| v)
    }
}

/// The operand stack of one run: a fixed array, as a body's depth is
/// bounded at compile time (`MAX_SPEC_STACK`), so a run allocates nothing.
/// Slots past `len` hold `Nil`, which owns nothing: only the live prefix is
/// dropped (`Drop`), not the whole array.
struct SpecStack {
    len: usize,
    items: std::mem::ManuallyDrop<[Value; MAX_SPEC_STACK]>,
}

impl Drop for SpecStack {
    // Cost: O(len).
    fn drop(&mut self) {
        let len = self.len;
        for v in self.items.iter_mut().take(len) {
            *v = Value::NIL;
        }
    }
}

impl SpecStack {
    // Cost: O(1).
    fn new() -> Self {
        Self {
            len: 0,
            items: std::mem::ManuallyDrop::new(std::array::from_fn(|_| Value::NIL)),
        }
    }

    // Cost: O(1).
    fn push(&mut self, v: Value) -> Option<()> {
        *self.items.get_mut(self.len)? = v;
        self.len += 1;
        Some(())
    }

    // Cost: O(1).
    fn pop(&mut self) -> Option<Value> {
        self.len = self.len.checked_sub(1)?;
        Some(std::mem::replace(&mut self.items[self.len], Value::NIL))
    }

    // Cost: O(1).
    fn last(&self) -> Option<&Value> {
        self.items.get(self.len.checked_sub(1)?)
    }
}

impl Interpreter {
    /// Run the compiled body of `plan` for the call on `target` with `args`,
    /// compiling it first when the method's feedback has settled. `Some`:
    /// the call's result. `None`: there is no body, it may not run for this
    /// call, or it bailed; nothing was changed. `lean_args` is the plan's
    /// `lean_args_ok` answer for these arguments, filled in when asked here.
    // Cost: O(n), n = body ops, each O(1) (an accessor read is one lane
    // probe); the first run after the feedback settles adds the O(n) compile.
    pub(crate) fn try_planned_method_spec(
        &mut self,
        plan: &super::vm_method_call_plan::MethodCallPlan,
        target: &Value,
        args: &[Value],
        lean_args: &mut Option<bool>,
    ) -> Option<Value> {
        if !super::vm_spec_tier::spec_tier_enabled()
            || !plan.lean
            || plan.private
            || plan.container_params
            || plan.named_slurpy
            || plan.where_guard.is_some()
            || plan.attr_defaults != (false, false)
        {
            return None;
        }
        let def = &*plan.def;
        let cc = def.compiled_code.as_deref()?;
        // The slot frame's copy when the plan has one (its attribute sites
        // are the ones the slot frame warms), else the method's own code.
        let body_code = plan.slot_body.as_deref().unwrap_or(cc);
        #[cfg(feature = "jit")]
        let settled = cc.jit.spec.settled();
        #[cfg(not(feature = "jit"))]
        let settled = false;
        let spec = match plan.spec.get() {
            Some(spec) => spec?,
            None if settled => plan.spec.get_or_compile(|| {
                let compiled =
                    super::vm_spec_body::SpecBody::compile(def, cc, body_code, plan.owner, args);
                match &compiled {
                    Some(body) => super::vm_spec_tier::record_specialization(body.guard_count()),
                    None => super::vm_spec_tier::record_declined(),
                }
                compiled
            })?,
            None => return None,
        };
        if spec.disabled.load(Relaxed) {
            return None;
        }
        if spec.entry_tuple.len() != args.len()
            || !spec
                .entry_tuple
                .iter()
                .zip(args)
                .all(|(kind, arg)| crate::opcode::spec_profile::observed_kind(arg) == *kind)
        {
            super::vm_spec_tier::record_tuple_miss();
            return None;
        }
        // The process gates every kernel asks (`try_method_kernel`), the slot
        // frame's entry state, and, for a body that stores, the store lane's
        // program-wide latches (`commit_phase_stores`).
        if super::vm_jit::USER_INFIX_DECLS.load(Relaxed) != 0
            || self.dispatch.any_routine_rewrapped()
            || !self.slot_frame_entry_ok(&plan.slot_atomic_names)
            || (spec.stores
                && (!self.mark_ctx.store_flags_clear()
                    || !self.coherence.pending_alias_bind_names.is_empty()))
        {
            return None;
        }
        if !spec.args_proved.load(Relaxed) {
            if !*lean_args.get_or_insert_with(|| self.lean_args_ok(def, args)) {
                return None;
            }
            if spec.kinds_fix_arg_gate() && self.param_types_fix_arg_gate(def) {
                spec.args_proved.store(true, Relaxed);
            }
        }
        let mut stores = SpecStores::new();
        let value = self
            .run_spec_body(spec, body_code, target, args, &mut stores)
            .and_then(|v| self.spec_return_value(spec, plan, cc, v))
            .filter(|_| self.commit_spec_stores(body_code, target, &mut stores));
        let Some(value) = value else {
            if spec.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_SPEC_BAIL_STREAK {
                spec.disabled.store(true, Relaxed);
            }
            super::vm_spec_tier::record_deopt(super::vm_spec_tier::DeoptReason::Unhandled);
            return None;
        };
        spec.bail_streak.store(0, Relaxed);
        super::vm_spec_tier::record_entry();
        self.dispatch.discard_pending_call_arg_sources();
        self.coherence.pending_rw_writeback_sources.clear();
        if spec.returns_self {
            return Some(value);
        }
        Some(super::vm_method_body_run::method_frame_result_sharing(
            target, value,
        ))
    }

    /// No positional parameter's type looks at more than the argument's kind
    /// or class: none is a subset (a `where` on the value), a coercion or a
    /// parameterized type. With `SpecBody::kinds_fix_arg_gate`, one passing
    /// argument gate holds for every later call with the same entry kinds.
    // Cost: O(p), p = parameters.
    fn param_types_fix_arg_gate(&self, def: &crate::runtime::MethodDef) -> bool {
        let subsets = &self.types.registry().subsets;
        def.param_defs.iter().all(|pd| {
            pd.where_constraint.is_none()
                && pd.type_constraint.as_deref().is_none_or(|t| {
                    let root = t.split(':').next().unwrap_or(t);
                    !t.contains(['(', '[', '{']) && !subsets.contains_key(root)
                })
        })
    }

    /// The body's value `v` as the method returns it under its return spec
    /// (`SpecReturn`). A checked spec runs the frame's check for a result
    /// kind it has not passed yet, and remembers a kind that decides it;
    /// `None` (a bail, so the frame reports the failure) when the check
    /// fails or the kind does not decide it.
    // Cost: O(1) for a remembered kind; the frame's return check otherwise.
    fn spec_return_value(
        &mut self,
        spec: &SpecBody,
        plan: &super::vm_method_call_plan::MethodCallPlan,
        cc: &CompiledCode,
        v: Value,
    ) -> Option<Value> {
        use super::vm_spec_body::{SpecReturn, kind_fixes_type_check};
        match spec.ret {
            SpecReturn::Plain => return Some(v),
            SpecReturn::Nil => return Some(Value::NIL),
            SpecReturn::Checked => {}
        }
        let kind = crate::opcode::spec_profile::observed_kind(&v);
        if spec.ret_kinds.iter().any(|k| k.load(Relaxed) == kind) {
            return Some(v);
        }
        let root = plan
            .def
            .return_type
            .as_deref()
            .and_then(|t| t.split(':').next())?;
        if !kind_fixes_type_check(kind) || self.types.registry().subsets.contains_key(root) {
            return None;
        }
        let checked = self
            .finalize_planned_return(cc, &plan.def, plan.owner, Ok(v))
            .ok()?;
        if let Some(free) = spec.ret_kinds.iter().find(|k| k.load(Relaxed) == 0) {
            free.store(kind, Relaxed);
        }
        Some(checked)
    }

    /// The evaluation of `spec` over a stack of values. `None`: a bail.
    // Cost: O(n), n = ops (every jump goes forward).
    fn run_spec_body(
        &mut self,
        spec: &SpecBody,
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
        stores: &mut SpecStores,
    ) -> Option<Value> {
        let mut stack = SpecStack::new();
        // The body's `my` scalars: `Any` until stored, as a fresh `my $x`.
        let mut locals: [Value; MAX_SPEC_LOCALS] = std::array::from_fn(|i| {
            if i < usize::from(spec.locals) {
                Value::package(crate::symbol::wk::any())
            } else {
                Value::NIL
            }
        });
        let mut pc = 0usize;
        while let Some(op) = spec.ops.get(pc) {
            pc += 1;
            match *op {
                SOp::Const(idx) => stack.push(body.constants.get(idx as usize)?.clone())?,
                SOp::Nil => stack.push(Value::NIL)?,
                SOp::Param(i) => {
                    let arg = args.get(usize::from(i))?;
                    if !(arg.is_inert_scalar_store_payload()
                        || arg.plain_instance_class().is_some())
                    {
                        return None;
                    }
                    stack.push(arg.clone())?;
                }
                SOp::SelfValue => stack.push(receiver.clone())?,
                SOp::Attr(idx) => {
                    let v = match stores.get(idx) {
                        Some(v) => v.clone(),
                        None => Self::spec_attr_read(body, idx as usize, receiver)?,
                    };
                    stack.push(v)?;
                }
                SOp::Accessor(name, memo) => {
                    let target = stack.pop()?;
                    match self.kernel_accessor_read(&spec.accessor_slots, memo, &target, name) {
                        AccessorRead::Value(v) => stack.push(v.into_value())?,
                        AccessorRead::NotHeld | AccessorRead::Bail => return None,
                    }
                }
                SOp::NoArrayShare => {
                    if !stack.last()?.is_never_array_share_source() {
                        return None;
                    }
                }
                SOp::AttrStore(idx) => {
                    let v = stack.pop()?;
                    if !v.is_inert_scalar_store_payload() {
                        return None;
                    }
                    let item = stores.items.get_mut(stores.len)?;
                    *item = (idx, v);
                    stores.len += 1;
                }
                SOp::LocalGet(k) => stack.push(locals.get(usize::from(k))?.clone())?,
                SOp::LocalSet(k) => {
                    // An item-ish value (an aggregate held in a scalar)
                    // reads back itemized from a real `my`: refuse it.
                    let v = stack.pop()?;
                    if !(v.is_inert_scalar_store_payload() || v.plain_instance_class().is_some())
                    {
                        return None;
                    }
                    *locals.get_mut(usize::from(k))? = v;
                }
                SOp::Decont => {
                    let v = stack.pop()?;
                    stack.push(v.deref_container())?;
                }
                SOp::Arith(sym) => {
                    let b = KV::of(&stack.pop()?)?;
                    let a = KV::of(&stack.pop()?)?;
                    stack.push(kv::arith(sym, &a, &b)?.into_value())?;
                }
                SOp::NumCmp(cmp) => {
                    let b = KV::of(&stack.pop()?)?;
                    let a = KV::of(&stack.pop()?)?;
                    stack.push(kv::num_cmp(cmp, &a, &b)?.into_value())?;
                }
                SOp::StrEq(negate) => {
                    let b = KV::of(&stack.pop()?)?;
                    let a = KV::of(&stack.pop()?)?;
                    stack.push(kv::str_eq(&a, &b, negate)?.into_value())?;
                }
                SOp::Not => {
                    let v = KV::of(&stack.pop()?)?;
                    stack.push(Value::truth(!self.kernel_truthy(&v)?))?;
                }
                SOp::Dup => {
                    let top = stack.last()?.clone();
                    stack.push(top)?;
                }
                SOp::Pop => {
                    stack.pop()?;
                }
                SOp::JumpIfFalse(t) => {
                    let v = KV::of(&stack.pop()?)?;
                    if !self.kernel_truthy(&v)? {
                        pc = usize::from(t);
                    }
                }
                SOp::JumpIfTrue(t) => {
                    let v = KV::of(stack.last()?)?;
                    if self.kernel_truthy(&v)? {
                        pc = usize::from(t);
                    }
                }
                SOp::Jump(t) => pc = usize::from(t),
                SOp::Ret => return stack.pop(),
            }
        }
        stack.pop()
    }

    /// The receiver's scalar attribute behind local slot `idx` of `body`, as
    /// the slot frame reads it (`slot_frame_attr_read`): through the body's
    /// attribute-site cache, looking through the attribute's container.
    /// `None` when the site is cold or holds another layout.
    // Cost: O(1).
    fn spec_attr_read(body: &CompiledCode, idx: usize, receiver: &Value) -> Option<Value> {
        let (layout_id, slot) = body.attr_sites.cached(body.attr_site_words(), idx)?;
        let ValueView::Instance { attributes, .. } = receiver.view() else {
            return None;
        };
        attributes.peek(|map| {
            if map.layout()?.id() != layout_id || map.has_undeclared() {
                return None;
            }
            Some(map.slot_vivify(slot)?.deref_container())
        })
    }

    /// Store every buffered value into `receiver`'s attributes as one step,
    /// or none, as a phase-step kernel commits its stores
    /// (`commit_phase_stores`, ADR-22710 D3). `false`: nothing was stored.
    // Cost: O(s), s = stores.
    fn commit_spec_stores(
        &mut self,
        body: &CompiledCode,
        receiver: &Value,
        stores: &mut SpecStores,
    ) -> bool {
        if stores.len == 0 {
            return true;
        }
        let Some(attributes) = Self::self_instance_attrs(receiver) else {
            return false;
        };
        let words = body.attr_site_words();
        let allow_typed = self.types.registry().subsets.is_empty();
        if stores.len == 1 {
            // One store, the common setter: the single-slot store (no
            // all-or-nothing step needed).
            let (idx, value) = stores.take(0);
            let Some((layout_id, slot)) = body.attr_sites.cached(words, idx as usize) else {
                return false;
            };
            return match attributes.store_slot_checked(layout_id, slot, value, allow_typed) {
                Ok(key) => {
                    self.types.record_build_attr_write(&attributes, key);
                    true
                }
                Err(_) => false,
            };
        }
        let mut layout = None;
        let mut items = Vec::with_capacity(stores.len);
        for i in 0..stores.len {
            let (idx, value) = stores.take(i);
            let Some((layout_id, slot)) = body.attr_sites.cached(words, idx as usize) else {
                return false;
            };
            // The compiler refused atomic names and stores each slot once.
            if *layout.get_or_insert(layout_id) != layout_id {
                return false;
            }
            items.push((slot, value));
        }
        let Some(layout_id) = layout else {
            return false;
        };
        match attributes.store_slots_checked(layout_id, items, allow_typed) {
            Ok(keys) => {
                for key in keys {
                    self.types.record_build_attr_write(&attributes, key);
                }
                true
            }
            Err(_) => false,
        }
    }
}
