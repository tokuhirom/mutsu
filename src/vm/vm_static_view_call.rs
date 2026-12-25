//! A by-name call of a routine that the running code declares below its
//! unit's top level, under the static-outer latch (ADR-12529 amendment A1
//! (b), #18787): the call runs the routine's code object of this activation,
//! whose capture is the declaring scope's static view, so the callee's frame
//! links to its declaring block (`$CALLER::OUTER::x` read from code it calls).

use super::*;
use crate::vm::vm_call_func_ops::{CodeVarBinding, CodeVarSite};

impl Interpreter {
    /// The env key naming the declaration of `name` visible in the running
    /// scope of `code`.
    // Cost: O(n), n = bytes of the name.
    fn static_view_plan_key(code: &CompiledCode, name: Symbol) -> String {
        crate::meta_ns::MetaNs::StaticViewPlan.owned_key_from_parts(&[
            name.as_str(),
            &(code as *const CompiledCode as usize).to_string(),
        ])
    }

    /// Whether `code` declares `name` in several scopes that do not see the
    /// same lexicals, so that the name alone does not tell the static view.
    // Cost: O(k * v), k = `code`'s plans named `name`, v = slots per view.
    fn static_view_is_ambiguous(code: &CompiledCode, name: Symbol) -> bool {
        let mut plans = code.sub_decl_plans_named(name);
        let Some(first) = plans.next() else {
            return false;
        };
        plans.any(|p| p.static_view_slots != first.static_view_slots)
    }

    /// Bind plan `idx` as the declaration of its name that the declaring scope
    /// sees, when `code` declares the name in other scopes too. The binding is
    /// the block's own, so it ends with the block.
    // Cost: O(1) for code with no static view; otherwise as
    // `static_view_is_ambiguous`, plus one env write when it is.
    pub(super) fn note_static_view_plan(&mut self, code: &CompiledCode, idx: u32) {
        if !code.may_declare_static_view_routine() {
            return;
        }
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return;
        };
        if plan.static_view_slots.is_empty() || !Self::static_view_is_ambiguous(code, plan.name) {
            return;
        }
        let key = Self::static_view_plan_key(code, plan.name);
        self.env_mut().insert(key, Value::int(i64::from(idx)));
    }

    /// The declaration of `name` that the running scope of `code` sees, when
    /// it carries a static view. Sibling and nested blocks may each declare a
    /// routine of the name, over different variables.
    // Cost: as `static_view_is_ambiguous`, plus one env read when it is.
    pub(super) fn static_view_plan<'c>(
        &self,
        code: &'c CompiledCode,
        name: Symbol,
    ) -> Option<&'c crate::opcode::CompiledSubDeclPlan> {
        if !code.may_declare_static_view_routine() {
            return None;
        }
        if !Self::static_view_is_ambiguous(code, name) {
            return code
                .sub_decl_plans_named(name)
                .next()
                .filter(|p| !p.static_view_slots.is_empty());
        }
        let idx = self
            .env()
            .get(&Self::static_view_plan_key(code, name))?
            .as_int()?;
        code.sub_decl_plans
            .get(usize::try_from(idx).ok()?)
            .filter(|p| p.name == name)
    }

    /// Run the by-name call of `name_idx` on the activation's code object
    /// when this code declares the routine with a static view
    /// (`CompiledSubDeclPlan::static_view_slots`); `None` otherwise.
    // Cost: O(a + p), a = the call's arguments (a Junction declines), p = this
    // code's routine declarations, to find the plan;
    // plus the capture (`capture_lexsub_activation`) for a routine that has
    // a static view.
    pub(super) fn try_static_view_call(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<(), RuntimeError>> {
        if !code.may_declare_static_view_routine() {
            return None;
        }
        let name = code.const_sym(name_idx);
        self.static_view_plan(code, name)?;
        // A Junction argument, positional or named, has to reach the slow
        // dispatch, which autothreads it, as every other fast call path leaves
        // it to (#20303).
        fn is_junction(v: &Value) -> bool {
            match v.view() {
                ValueView::Junction { .. } => true,
                ValueView::VarRef { value, .. } => is_junction(value),
                ValueView::Pair(_, value) => is_junction(value),
                _ => false,
            }
        }
        let arity_usize = arity as usize;
        if self.stack.len() >= arity_usize
            && self.stack[self.stack.len() - arity_usize..]
                .iter()
                .any(is_junction)
        {
            return None;
        }
        let own = self.resolve_code_var_unshadowed(name.as_str());
        if !matches!(own.view(), ValueView::Sub(_)) {
            return None;
        }
        let captured = self.capture_lexsub_activation(code, own);
        Some(self.exec_call_on_code_var_op(
            code,
            name_idx,
            arity,
            arg_sources_idx,
            CodeVarSite::default(),
            CodeVarBinding::Bound(captured),
            compiled_fns,
        ))
    }
}
