//! A qualified method call on an object (`self.A::m($x)`, `$o.Parent::m`)
//! replays the method its slow dispatch resolved last time for the same
//! receiver class.
//!
//! A qualified name matches no inline cache, plan or method-table row, so
//! every such call ran the whole `CallMethodMut` probe chain and then
//! `dispatch_qualified_call`, which on every call remaps the qualifier,
//! clones the receiver's MRO, checks composed roles, scans the qualifier's
//! public attributes and resolves the method again. All of that is a function
//! of the receiver's class, the qualified name as written and the class
//! registry, so the slow path records its answer
//! ([`Interpreter::record_qualified_method`]) and this lane replays it under
//! the same registry write generation.
//!
//! # Why a replay answers what the slow path would
//!
//! The slow path records only an answer that depends on nothing else:
//!
//! * the qualifier is a class (not a role, whose concretization and default
//!   type bindings depend on the calling method), named as written after the
//!   lexical remap (not found by the running package), and not `Mu`, `Any`
//!   or `Cool` (the universal-base coercions);
//! * the method is an ordinary compiled `only` method, not `new`, not
//!   private, and its call entered no wrap chain;
//! * the receiver is an ordinary instance.
//!
//! On a replay the lane checks again what can change without a registry
//! write: the lexical remap of the written qualifier (another scope may name
//! another class), a wrap of the method, a user `^find_method`, a pending
//! accessor-ref request. It takes any call whose arguments the probe chain
//! hands on unchanged: plain values. A call with a named argument, a
//! variable's own cell or an `Array`/`Hash` (`self.A::copy($from, :$clone)`)
//! is taken only when the method has a call plan for it, which was decided
//! for exactly those argument kinds, as the plain-method lane takes one. A
//! spread (`|@a`) is not taken.
//! It then runs the frame exactly as `dispatch_qualified_call` does: the
//! qualifier's dispatch frame (deferral follows the qualifier's chain), the
//! resolved body, the attribute commit and the returned-Proxy fetch. The body
//! runs through the method's call plan (`vm_method_call_plan`, the lean or
//! slot frame a plain call replays), keyed by the argument types with a
//! marker of its own; a method with no plan runs through
//! `run_resolved_method_compiled_or_treewalk` as before.

use super::*;

/// One recorded resolution of a qualified method call.
#[derive(Debug)]
pub(crate) struct QualifiedMethodMemo {
    /// The qualifier as written in the call.
    written: String,
    /// The qualifier after the lexical remap: the class dispatched to.
    qualifier: String,
    /// The method name without the qualifier.
    actual: String,
    /// `actual`, interned once.
    actual_sym: Symbol,
    owner: Symbol,
    def: std::sync::Arc<crate::runtime::MethodDef>,
}

impl Interpreter {
    /// Record the answer of a qualified call the slow path just resolved
    /// (`method` is the name as called: `written` qualifier, `actual` name),
    /// when it depends only on the receiver's class, the name and the
    /// registry (module docs). The caller has checked the receiver is an
    /// instance and the call entered no wrap chain.
    // Cost: O(1) amortized, plus a clone of the method definition.
    pub(crate) fn record_qualified_method(
        &mut self,
        class: Symbol,
        method: &str,
        (written, actual): (&str, &str),
        qualifier: &str,
        owner: Symbol,
        def: &crate::runtime::MethodDef,
    ) {
        if def.is_multi
            || def.is_private
            || def.compiled_code.is_none()
            || actual == "new"
            || matches!(qualifier, "Mu" | "Any" | "Cool")
            || self.types.registry().roles.contains_key(qualifier)
            || !self.types.registry().classes.contains_key(qualifier)
        {
            return;
        }
        let generation = self.types.registry_write_generation();
        let caches = &mut self.caches;
        if caches.qualified_method_memo_generation != generation
            || caches.qualified_method_memo.len() >= 256
        {
            caches.qualified_method_memo_generation = generation;
            caches.qualified_method_memo.clear();
        }
        caches.qualified_method_memo.insert(
            (class, Symbol::intern(method)),
            std::sync::Arc::new(QualifiedMethodMemo {
                written: written.to_string(),
                qualifier: qualifier.to_string(),
                actual: actual.to_string(),
                actual_sym: Symbol::intern(actual),
                owner,
                def: std::sync::Arc::new(def.clone()),
            }),
        );
    }

    /// Answer a qualified `CallMethod` / `CallMethodMut` from its recorded resolution,
    /// popping the receiver and arguments. `None`: the call keeps the probe
    /// chain, and nothing was changed.
    // Cost: O(a) to decide, a = arguments, plus one env lookup for the
    // qualifier's remap; then the method body.
    pub(super) fn try_qualified_method_lane(
        &mut self,
        code: &CompiledCode,
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.caches.qualified_method_memo.is_empty()
            || modifier_idx.is_some()
            || quoted
            || self.accessor_ref().get()
            || self.caches.qualified_method_memo_generation
                != self.types.registry_write_generation()
        {
            return None;
        }
        let arity = arity as usize;
        let base = self.stack.len().checked_sub(arity + 1)?;
        let ValueView::Instance { class_name, .. } = self.stack[base].view() else {
            return None;
        };
        let memo = self
            .caches
            .qualified_method_memo
            .get(&(class_name, name.sym))?
            .clone();
        if !self.stack[base + 1..].iter().all(qualified_plan_arg)
            || self.types.registry().method_name_ever_wrapped(&memo.actual)
            || self.lexical_env_remap_name(&memo.written) != memo.qualifier
        {
            return None;
        }
        // `true` means a `|` spread at the call site.
        let decoded = self.decode_arg_sources_shared(code, arg_sources_idx);
        if decoded.as_ref().is_some_and(|(_, spread)| *spread) {
            return None;
        }
        let args = self.stack.split_off(base + 1);
        let target = self.stack.pop()?;
        let plan = self.qualified_method_plan(&memo, name.sym, &target, &args);
        let plain = args.iter().all(qualified_lane_arg);
        if !plain && plan.is_none() {
            self.stack.push(target);
            self.stack.extend(args);
            return None;
        }
        // With no source to publish the companion slots are stale ones.
        if decoded.is_none() {
            self.dispatch.call_arg_source_slots.clear();
        }
        self.dispatch
            .set_pending_call_arg_sources_shared(decoded.map(|(names, _)| names));
        let (target, args) = match plan {
            Some(plan) => match self.replay_qualified_plan(&memo, &plan, target, args) {
                Ok(result) => {
                    crate::vm::vm_stats::record_dispatch_entry_outcome(
                        "callmethod",
                        "qualified-lane",
                    );
                    return Some(result);
                }
                Err(declined) => declined,
            },
            None => (target, args),
        };
        if !plain {
            self.stack.push(target);
            self.stack.extend(args);
            return None;
        }
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "qualified-lane");
        Some(self.run_qualified_method_memo(&memo, target, args))
    }

    /// `dispatch_qualified_call`'s frame around the recorded method, run
    /// through the resolved-method runner: the call has no plan
    /// (`vm_method_call_plan`), or its plan declined these arguments.
    // Cost: the method body.
    fn run_qualified_method_memo(
        &mut self,
        memo: &QualifiedMethodMemo,
        target: Value,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return Err(RuntimeError::new(
                "qualified method lane: receiver is not an instance",
            ));
        };
        let pushed = self.push_method_dispatch_frame(
            &memo.qualifier,
            &memo.actual,
            &args,
            target.clone(),
            None,
        )?;
        let run = self.run_resolved_method_compiled_or_treewalk(
            &memo.qualifier,
            memo.owner.as_str(),
            &memo.actual,
            (*memo.def).clone(),
            attributes.to_map(),
            args,
            Some(target.clone()),
        );
        if pushed {
            self.dispatch.pop_method_dispatch();
        }
        self.dispatch.pop_method_samewith_context();
        let (result, updated) = run?;
        attributes.commit_attrs(updated);
        self.fetch_qualified_proxy(memo, result, &attributes)
    }

    /// The call plan for this qualified call's argument types, decided once
    /// per key and registry generation. The key is the plain lane's (receiver
    /// class, method as called, argument type keys) plus a marker, so it
    /// never meets a plain call's plan.
    // Cost: O(a), a = arguments; O(p * a) once per key (the plan's gate).
    fn qualified_method_plan(
        &mut self,
        memo: &QualifiedMethodMemo,
        called: Symbol,
        target: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>> {
        let class = target.as_instance()?.class_name;
        let mut arg_keys = Vec::with_capacity(args.len() + 1);
        if !args.is_empty() && !self.plain_lane_arg_keys_into(args, &mut arg_keys) {
            return None;
        }
        arg_keys.push(super::vm_method_plan_arg_kinds::qualified_call_marker());
        let key = (class, called, arg_keys);
        if let Some(plan) = self.method_call_plan_lookup(&key) {
            // A guarded plan skips the `where` clauses its guard answered.
            return Self::pick_method_call_plan(&plan?, args);
        }
        let plan = self.method_call_plan_for(memo.actual_sym, memo.owner, &memo.def, target, args);
        self.store_method_call_plan(key, plan.clone());
        plan
    }

    /// Run the call through `plan` inside the qualifier's dispatch frame, as
    /// `replay_method_call_plan` runs a plain call. `Err` hands back the
    /// receiver and arguments, unchanged, when a per-call check declines.
    // Cost: the method body, plus O(a) per-call checks, a = arguments.
    fn replay_qualified_plan(
        &mut self,
        memo: &QualifiedMethodMemo,
        plan: &super::vm_method_call_plan::MethodCallPlan,
        target: Value,
        mut args: Vec<Value>,
    ) -> Result<Result<Value, RuntimeError>, (Value, Vec<Value>)> {
        let Some(peek) = target.as_instance() else {
            return Err((target, args));
        };
        let (class_sym, attrs) = (peek.class_name, peek.attributes.clone());
        if !self.method_call_plan_admits(plan, &mut args) {
            return Err((target, args));
        }
        let mut lean_args = None;
        let mut resume = None;
        if let Some(result) = self.try_planned_method_kernel(
            (plan, memo.actual_sym),
            &target,
            &args,
            &mut lean_args,
            &mut resume,
        ) {
            return Ok(result);
        }
        self.dispatch.method_dispatch_pure = false;
        let pushed = match self.push_method_dispatch_frame(
            &memo.qualifier,
            &memo.actual,
            &args,
            target.clone(),
            None,
        ) {
            Ok(pushed) => pushed,
            Err(e) => return Ok(Err(e)),
        };
        if plan.named_slurpy {
            self.promote_method_named_slurpy_args(&plan.def, &mut args);
            lean_args = None;
        }
        let run = self.run_planned_method_frame(
            (class_sym, memo.actual_sym),
            plan,
            Some(&attrs),
            args,
            target,
            (lean_args, resume),
        );
        if pushed {
            self.dispatch.pop_method_dispatch();
        }
        self.dispatch.pop_method_samewith_context();
        let (result, reconciled) = match run {
            Ok(done) => done,
            Err(e) => return Ok(Err(e)),
        };
        // The live cell holds the body's writes; only a `:=`-adjusted
        // snapshot is committed (`finish_compiled_method_mut_call`).
        if let Some(map) = reconciled {
            attrs.commit_attrs(map);
        }
        Ok(self.fetch_qualified_proxy(memo, result, &attrs))
    }

    /// `dispatch_qualified_call`'s fetch of a returned Proxy.
    // Cost: O(1) unless the result is a Proxy to fetch.
    fn fetch_qualified_proxy(
        &mut self,
        memo: &QualifiedMethodMemo,
        result: Value,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
    ) -> Result<Value, RuntimeError> {
        if result.is_proxy_value()
            && self.should_fetch_returned_proxy(&memo.qualifier, &memo.actual)
            && matches!(result.view(), ValueView::Proxy { .. })
        {
            return self.proxy_fetch(&result, None, &memo.qualifier, &attributes.to_map(), 0);
        }
        Ok(result)
    }
}

/// An argument a call plan may be decided for (`plan_arg_kind_ok`) that no
/// probe in the chain rewrites or reifies on the way: a plain value, an
/// `Array`/`Hash`, or a variable's own cell holding one, alone or as a named
/// argument's value.
// Cost: O(1).
fn qualified_plan_arg(arg: &Value) -> bool {
    let holds_plain = |v: &Value| {
        let plain =
            |v: &Value| qualified_lane_arg(v) || v.is_array_view_value() || v.is_hash_view_value();
        !v.needs_hllize_for_binding()
            && if v.is_container_ref() {
                plain(&v.deref_container())
            } else {
                plain(v)
            }
    };
    match arg.is_string_pair_value().then(|| arg.view()) {
        Some(ValueView::Pair(_, value)) => holds_plain(value),
        _ => holds_plain(arg),
    }
}

/// An argument the probe chain passes to the qualified dispatch unchanged:
/// not a container, Pair (named argument), Slip, Proxy or a lazy value.
// Cost: O(1).
fn qualified_lane_arg(arg: &Value) -> bool {
    !arg.is_container_ref()
        && matches!(
            arg.view(),
            ValueView::Int(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
                | ValueView::Instance { .. }
                | ValueView::Package(_)
        )
}
