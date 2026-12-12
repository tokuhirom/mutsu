//! Deferring and materializing routine registrations (ADR-19845 / ADR-21203).
//!
//! PROTOTYPE. See `runtime::function_table_pending` for the data and the
//! debug assertions that enforce "materialize before reading".

use super::*;
use crate::runtime::function_table_pending::{PendingRegistration, pending_base_of};

impl Interpreter {
    /// Defer the `RegisterSub` op `idx` of `code` instead of running it, when
    /// `code` is the cache-served mainline being run and the declaration is
    /// one ADR-21203 §2.2 lets defer. Returns whether it was deferred.
    // Cost: O(1) plus the plan checks, O(p), p = the plan's parameters.
    pub(super) fn try_defer_registration(&mut self, code: &CompiledCode, idx: u32) -> bool {
        let Some(ctx) = self.module.registration_deferral.as_ref() else {
            return false;
        };
        if self.module.registration_materializing != 0
            || !std::ptr::eq(Arc::as_ptr(&ctx.code), code)
        {
            return false;
        }
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return false;
        };
        let package = self.current_package_sym();
        if package == crate::symbol::wk::global_package()
            || plan.name_chunk.is_some()
            || plan.frame_lexical.is_some()
            || plan.block_operator_set.is_some()
            || plan.multi
            || plan.is_export
            || !plan.export_tags.is_empty()
            || plan.supersede
            || plan.scope == crate::ast::SubScope::Our
            || !plan.custom_traits.is_empty()
            || plan.pass.declarator != crate::ast::RoutineDeclarator::Sub
            || plan.pass.nested_scope
            || plan.pass.lexical_hoist
            || !plan.signature_alternates.is_empty()
            || !plan.lexsub_free_aliases.is_empty()
            || plan.return_type.is_some()
            || (plan.site.0 != 0 && !self.dispatch.wraps.read().site_prototypes.is_empty())
            || crate::runtime::inline_package_subs::INLINE_PACKAGE_SUB_MARKERS
                .load(std::sync::atomic::Ordering::Relaxed)
        {
            return false;
        }
        let name = plan.name.resolve();
        if name == "MAIN"
            || name == "EXPORT"
            || name.contains(':')
            || Self::is_monkey_see_no_eval_routine(&name)
            || !plan.param_defs.iter().all(|p| {
                p.sub_signature.is_none()
                    && p.where_constraint.is_none()
                    && p.type_constraint.is_none()
                    && p.traits
                        .iter()
                        .all(|t| crate::parser::is_builtin_param_trait(t))
            })
            // A declarator doc attaches while the unit's docs are in hand.
            || (!ctx.documented.is_empty() && ctx.documented.contains(&format!("&{name}")))
            || plan.compiled_routine_keys.len() != 1
            || ctx
                .fns
                .get_lazy(&plan.compiled_routine_keys[0])
                .is_none_or(|f| f.has_nested_exports())
        {
            return false;
        }
        let key = crate::qualified::qualified(package, plan.name);
        let base = pending_base_of(key);
        let code_arc = ctx.code.clone();
        let fns_arc = ctx.fns.clone();
        let unit = self.current_unit;
        let loading_module = self.module.module_load_stack.last().cloned();
        let source_file = self.env().get("?FILE").cloned();
        let mut routines = self.routines_mut();
        let table = crate::runtime::cow_table_mut(&mut routines.functions);
        // A key the live table already has (a redeclaration, a re-load) keeps
        // its eager, error-raising path.
        if table.materialized_contains(key) {
            return false;
        }
        let first = table.push_pending(base, idx, || PendingRegistration {
            code: code_arc,
            fns: fns_arc,
            ops: vec![idx],
            package,
            unit,
            key,
            loading_module,
            source_file,
        });
        drop(routines);
        // As the eager registration does: name-keyed memos of `base` go.
        if first {
            self.invalidate_fn_resolution_for_keys([key]);
        }
        true
    }

    /// Register every routine deferred under `base`.
    // Cost: O(1) when nothing is pending; otherwise each deferred
    // declaration's ordinary registration.
    pub(crate) fn materialize_pending_base(&mut self, base: Symbol) {
        if !self.routines().functions.has_pending_base(base) {
            return;
        }
        let entries = {
            let mut routines = self.routines_mut();
            crate::runtime::cow_table_mut(&mut routines.functions).take_pending_base(base)
        };
        for entry in entries {
            self.replay_pending_registration(entry);
        }
    }

    /// Register every routine deferred directly under `package`.
    // Cost: O(p), p = pending entries, plus each taken declaration's
    // registration.
    pub(crate) fn materialize_pending_under(&mut self, package: &str) {
        if !self.routines().functions.has_pending() {
            return;
        }
        let entries = {
            let mut routines = self.routines_mut();
            crate::runtime::cow_table_mut(&mut routines.functions).take_pending_under(package)
        };
        for entry in entries {
            self.replay_pending_registration(entry);
        }
    }

    /// Register what is deferred under every package an indirect name
    /// (`::("A::B::c")`) walks through, whose stashes the lookup reads.
    // Cost: O(1) when nothing is pending; otherwise O(s · p), s = the name's
    // segments, p = pending entries.
    pub(crate) fn materialize_pending_for_indirect(&mut self, name: &str) {
        if !self.routines().functions.has_pending() {
            return;
        }
        let packages: Vec<Symbol> =
            crate::qualified::package_ancestors(Symbol::intern(name)).collect();
        for package in packages {
            self.materialize_pending_under(package.as_str());
        }
    }

    /// Register every deferred routine.
    // Cost: O(1) when nothing is pending; otherwise every deferred
    // declaration's ordinary registration.
    pub(crate) fn materialize_all_pending(&mut self) {
        if !self.routines().functions.has_pending() {
            return;
        }
        let entries = {
            let mut routines = self.routines_mut();
            crate::runtime::cow_table_mut(&mut routines.functions).take_all_pending()
        };
        for entry in entries {
            self.replay_pending_registration(entry);
        }
    }

    fn replay_pending_registration(&mut self, entry: PendingRegistration) {
        let saved_package = self.current_package_sym();
        let saved_unit = self.current_unit;
        self.set_current_package_sym(entry.package);
        self.current_unit = entry.unit;
        self.module.registration_materializing += 1;
        let loading = entry.loading_module.clone();
        let saved_file = self.env().get("?FILE").cloned();
        if let Some(file) = &entry.source_file {
            self.env_mut().insert("?FILE".to_string(), file.clone());
        }
        if let Some(module) = &loading {
            self.module.module_load_stack.push(module.clone());
        }
        for idx in &entry.ops {
            let result = self.exec_register_sub_op(&entry.code, *idx, &entry.fns);
            debug_assert!(
                result.is_ok(),
                "a deferred registration of `{}` failed: {:?}",
                entry.key,
                result.err().map(|e| e.message)
            );
        }
        if loading.is_some() {
            self.module.module_load_stack.pop();
        }
        match saved_file {
            Some(prev) => {
                self.env_mut().insert("?FILE".to_string(), prev);
            }
            None => {
                self.env_mut().remove("?FILE");
            }
        }
        self.module.registration_materializing -= 1;
        self.current_unit = saved_unit;
        self.set_current_package_sym(saved_package);
        // The load that deferred it would have recorded the key as one of its
        // module's routines (ADR-21203 §2.3).
        crate::runtime::cow_table_mut(
            &mut self.module.world.module_registered_functions.write_guard(),
        )
        .insert(entry.key);
    }
}
