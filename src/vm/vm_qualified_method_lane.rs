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
//! accessor-ref request. It takes only arguments the probe chain hands on
//! unchanged: plain values, no named or spread arguments, no containers.
//! It then runs the frame exactly as `dispatch_qualified_call` does: the
//! qualifier's dispatch frame (deferral follows the qualifier's chain), the
//! resolved body through `run_resolved_method_compiled_or_treewalk`, the
//! attribute commit and the returned-Proxy fetch.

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
    owner: Symbol,
    def: crate::runtime::MethodDef,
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
                owner,
                def: def.clone(),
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
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.caches.qualified_method_memo.is_empty()
            || modifier_idx.is_some()
            || quoted
            || arg_sources_idx.is_some()
            || self.accessor_ref().get()
            || self.caches.qualified_method_memo_generation
                != self.types.registry_write_generation()
            || crate::runtime::find_method_intercept::any_user_find_method()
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
        if !self.stack[base + 1..].iter().all(qualified_lane_arg)
            || self.types.registry().method_name_ever_wrapped(&memo.actual)
            || self.lexical_env_remap_name(&memo.written) != memo.qualifier
        {
            return None;
        }
        let args = self.stack.split_off(base + 1);
        let target = self.stack.pop()?;
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "qualified-lane");
        Some(self.run_qualified_method_memo(&memo, target, args))
    }

    /// `dispatch_qualified_call`'s frame around the recorded method.
    // Cost: the method body, plus O(1) frame bookkeeping.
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
            memo.def.clone(),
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
        if result.is_proxy_value()
            && self.should_fetch_returned_proxy(&memo.qualifier, &memo.actual)
            && matches!(result.view(), ValueView::Proxy { .. })
        {
            return self.proxy_fetch(&result, None, &memo.qualifier, &attributes.to_map(), 0);
        }
        Ok(result)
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
