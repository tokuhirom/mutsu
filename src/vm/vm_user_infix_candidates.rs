//! User-declared operator candidates the arithmetic opcodes defer to: the
//! list-associative `infix:<,>` overload and the captured / exported operator
//! families an arithmetic op consults before its core routine.

use super::*;
use crate::runtime::native_infix_dispatch::CoreInfixVerdict;

impl Interpreter {
    /// When the user has overloaded the list-associative comma operator
    /// (`sub infix:<,> {...}`), a bare value-list expression (`5, 5`) dispatches
    /// to that sub with ALL comma operands at once (raku's `infix:<,>` is
    /// list-associative), instead of building a `List`. Returns `true` when the
    /// call was made (result pushed); `false` when no override applies, in which
    /// case the operands are left on the stack for normal list construction.
    ///
    /// Guarded on the (normally empty) `user_declared_infix_ops` set so ordinary
    /// list construction pays only a set-emptiness check. Argument-list commas
    /// (`f(a, b)`) are compiled directly, not through `MakeArray`, so they are
    /// unaffected — matching raku, where `infix:<,>` overloads value lists only.
    pub(super) fn try_comma_overload(&mut self, n: u32) -> Result<bool, RuntimeError> {
        if n < 2
            || self.dispatch.user_declared_infix_ops.is_empty()
            || !self
                .dispatch
                .user_declared_infix_ops
                .contains_key("infix:<,>")
        {
            return Ok(false);
        }
        let n = n as usize;
        let start = self.stack.len() - n;
        let args: Vec<Value> = self.stack.drain(start..).collect();
        if let Some(def) = loan_env!(self, resolve_function_with_types("infix:<,>", &args))
            .ok()
            .flatten()
        {
            let empty_fns = CompiledFns::default();
            let result = self.compile_and_call_function_def(&def, args, &empty_fns)?;
            self.stack.push(result);
            Ok(true)
        } else {
            // No candidate matched the operand count: restore the stack and let
            // normal list construction proceed.
            for a in args {
                self.stack.push(a);
            }
            Ok(false)
        }
    }

    /// The materialized `&infix:<op>` family a `sub EXPORT` hook handed to the
    /// unit running right now, from `env`.
    ///
    /// The hook installs its value in the shared `env`, so a routine of
    /// ANOTHER unit (a role module that never imported the operator, loaded
    /// while the exporting module was still loading) would otherwise find the
    /// importer's family there and have its own `infix:<op>` replaced by it.
    /// Raku scopes the import to the importing unit (GH-15203). A unit that
    /// imported nothing under the name gets none; a unit that imported its own
    /// family gets that one.
    // Cost: O(1) hash probes, plus O(e) over the recorded EXPORT imports when
    // the executing unit imported none of the name, e = their count.
    pub(super) fn unit_visible_captured_family(&self, op_sym: Symbol) -> Option<Value> {
        let env_value = self
            .env()
            .get_sym(crate::runtime::dispatch_key::amp_sym(op_sym))
            .cloned();
        if !self.module.export_amp_override_names.contains(&op_sym) {
            return env_value;
        }
        // A multi candidate's `where` runs before the candidate has a frame:
        // its declaring unit is then the one asking, not the caller's.
        let unit = match self.lexicals.candidate_scope_unit {
            Some((unit, depth)) if depth == self.routine_stack().len() => unit,
            _ => self.executing_unit_sym(),
        };
        let mut imported_elsewhere = false;
        for ((file, name), value) in &self.module.unit_imported_callables {
            if *name != op_sym {
                continue;
            }
            if self.io.unit_of_source_sym(Some(*file)) == unit {
                return Some(value.clone());
            }
            imported_elsewhere = true;
        }
        if imported_elsewhere { None } else { env_value }
    }

    /// The captured family a `sub EXPORT` hook handed the running unit as
    /// `&{op_name}`, with its candidates; `None` when the unit has none.
    // Cost: as `unit_visible_captured_family`.
    fn exported_captured_family(&self, op_name: &str) -> Option<(Value, Vec<Value>)> {
        let value =
            Symbol::lookup(op_name).and_then(|op_sym| self.unit_visible_captured_family(op_sym))?;
        let ValueView::Sub(data) = value.view() else {
            return None;
        };
        let candidates = Self::captured_dispatch_candidates(&data)?;
        Some((value.clone(), candidates))
    }

    /// The plain (not `multi`) routine a `sub EXPORT` hook handed the running
    /// unit as `&{op_name}`; `None` when the unit has none.
    // Cost: as `unit_visible_captured_family`.
    fn exported_plain_operator(&self, op_name: &str) -> Option<Value> {
        let op_sym = Symbol::lookup(op_name)?;
        if !self.module.export_amp_override_names.contains(&op_sym) {
            return None;
        }
        let value = self.unit_visible_captured_family(op_sym)?;
        let ValueView::Sub(data) = value.view() else {
            return None;
        };
        Self::captured_dispatch_candidates(&data)
            .is_none()
            .then(|| value.clone())
    }

    /// [`Self::try_captured_candidates`] over the family a `sub EXPORT` hook
    /// handed the running unit as `&{op_name}`: `None` when the unit has no
    /// such family or none of its candidates accepts `args`, so the built-in
    /// operator runs.
    // Cost: O(c * p) to rank, c = candidates, p = parameters bound per
    // candidate, plus the winner's call.
    pub(crate) fn try_exported_captured_family(
        &mut self,
        op_name: &str,
        args: Vec<Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some((dispatcher, candidates)) = self.exported_captured_family(op_name) else {
            return Ok(None);
        };
        self.try_captured_candidates(&dispatcher, &candidates, op_name, args)
    }

    /// Try to dispatch a binary operation to a user-defined infix operator.
    /// Returns Some(result) if a user-defined candidate matched, None otherwise.
    pub(crate) fn try_user_infix(
        &mut self,
        op_name: &str,
        left: &Value,
        right: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // Fast bail when no `sub infix:<op>` is in scope. Without this, every
        // arithmetic op that falls off the Int/Num fast paths (Rat, mixed-type,
        // etc.) pays a full `resolve_function_with_types` -- which builds ~30
        // `format!` lookup keys and probes the registry -- only to get `None`.
        // `user_declared_infix_ops` is populated for every registered/imported
        // `infix:<...>` sub, so an op absent from it can never resolve to a user
        // infix; the set is empty in the overwhelming common case.
        if !self.user_infix_override(op_name) {
            return Ok(None);
        }
        // Set operators are also used by the tree-walking carrier path. That
        // path preserves VarRef/Scalar wrappers so a raw parameter can alias
        // its caller, but operator dispatch must match the values, not those
        // call-site containers. The bytecode set-op path performs the same
        // decontainerization before reaching this helper.
        let dispatch_arg = |value: &Value| {
            crate::runtime::types::unwrap_varref_value(value.clone()).into_descalarized()
        };
        let args = if matches!(
            op_name,
            "infix:<(elem)>"
                | "infix:<(cont)>"
                | "infix:<(&)>"
                | "infix:<∩>"
                | "infix:<(|)>"
                | "infix:<∪>"
        ) {
            vec![dispatch_arg(left), dispatch_arg(right)]
        } else {
            vec![left.clone(), right.clone()]
        };
        self.try_user_candidates(op_name, args, Some((left, right)))
    }

    /// Try to dispatch the list-associative operator `op_name` (`infix:<X>`)
    /// over all of `args` to the user candidates in scope. `None` when no
    /// candidate is in scope or none accepts `args`: the built-in operator
    /// runs, as rakudo's core candidate does.
    // Cost: O(1) when no `infix:<op>` is declared; else the ranking of the
    // operator's candidates and the winner's call.
    pub(crate) fn try_user_list_infix(
        &mut self,
        op_name: &str,
        args: Vec<Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        if !self.user_infix_override(op_name) && self.lexical_operator_dispatcher(op_name).is_none()
        {
            return Ok(None);
        }
        self.try_user_candidates(op_name, args, None)
    }

    /// The user candidates of `op_name` for `args`: the block-scoped imports
    /// first, then a captured family, a proto body, and the registry. `binary`
    /// is the operand pair of a two-operand call, which a core candidate of
    /// the operator competes against (ADR-0071).
    fn try_user_candidates(
        &mut self,
        op_name: &str,
        args: Vec<Value>,
        binary: Option<(&Value, &Value)>,
    ) -> Result<Option<Value>, RuntimeError> {
        // A custom EXPORT hook can return a materialized `&infix:<op>` value
        // whose candidates were private to the exporting compilation unit.
        // They are intentionally captured in the Sub, not left in the global
        // registry. Dispatch that captured family directly here; resolving the
        // operator by name would otherwise find the core candidate and lose the
        // exported overload. A non-matching captured candidate must decline so
        // the ordinary core operator can still handle recursive calls on values
        // such as `Order` made from inside the exported candidate itself.
        // `&{op_name}` is looked up through the per-name memo of its interned
        // code-variable key, not built with a `format!` and interned again on
        // every operator call (#10111).
        // The candidates a block-scoped `use` imported for this op come first:
        // the winner is called as a multi candidate, whose `callsame` reaches
        // this operator's own body, and no winner leaves the call to that
        // body (ADR-8751 stage 2).
        if let Some(result) = self.try_lexical_operator_candidates(op_name, args.clone()) {
            return result;
        }
        if let Some((dispatcher, mut candidates)) = self.exported_captured_family(op_name) {
            // The unit's own `multi`s of the operator join the family.
            candidates.extend(self.unit_declared_operator_candidates(op_name));
            // The family's candidates are ranked by narrowness like any other
            // multi (and compete with the operator's core candidates): a
            // re-exported family lists them in stash order, so taking the first
            // one that binds picked `Date()` over `DateTime()` for a DateTime
            // operand (Red's `infix:<==>`). A call none accepts declines to the
            // core operator.
            return self.try_captured_candidates(&dispatcher, &candidates, op_name, args);
        }
        // A plain `sub` handed out as `&infix:<op>` is a lexical declaration of
        // the operator: it hides the core candidates and takes every call.
        if let Some(sub) = self.exported_plain_operator(op_name) {
            return self.vm_call_on_value(sub, args, None).map(Some);
        }
        // A proto body is the operator's entry point, even when a multi
        // candidate matches. Its body may answer directly or dispatch through
        // {*} after doing its own work.
        if let Some(result) = self.vm_try_run_nontrivial_proto_body(
            op_name,
            args.clone(),
            &CompiledFns::default(),
            &crate::runtime::call_site::CallSite::none(),
        ) {
            return result.map(Some);
        }
        if let Some(def) = loan_env!(self, resolve_function_with_types(op_name, &args))
            .ok()
            .flatten()
        {
            // The native implementation is a *candidate*, not a fallback
            // (ADR-0071): a user `multi infix:<+>($a, $b)` joins the operator's
            // candidate set and only takes the call when it out-narrows the
            // core set. Reporting "no user candidate" here leaves the native
            // path to run, which is exactly what rakudo's core candidate does.
            if let Some((left, right)) = binary {
                // The ranking reads the operands' types: a `WrapVarRef`-tagged
                // variable operand (`@l ⊆ @r` compiled as an `InfixFunc`) is
                // ranked as the value it holds.
                let left = &crate::runtime::types::unwrap_varref_value(left.clone());
                let right = &crate::runtime::types::unwrap_varref_value(right.clone());
                match self.core_infix_candidate_wins(op_name, &def, left, right) {
                    CoreInfixVerdict::Core => return Ok(None),
                    CoreInfixVerdict::Tie(core) => {
                        return Err(self.core_infix_tie_error(op_name, &def, core, left, right));
                    }
                    CoreInfixVerdict::User => {}
                }
            }
            let empty_fns = CompiledFns::default();
            let result = self.compile_and_call_function_def(&def, args, &empty_fns)?;
            return Ok(Some(result));
        }
        Ok(None)
    }
}
