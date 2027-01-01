//! Deferring and materializing routine registrations (ADR-19845 / ADR-21203).
//!
//! See `runtime::function_table_pending` for the data and the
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
        if self.module.registration_materializing != 0 {
            return false;
        }
        // The mainline itself, or a `sub` chunk of one of its top-level class
        // bodies (ADR-21203 amendment A2.2).
        let (code_arc, fns_arc, in_class_body) = if std::ptr::eq(Arc::as_ptr(&ctx.code), code) {
            (ctx.code.clone(), ctx.fns.clone(), false)
        } else if let Some((chunk_code, chunk_fns)) = &ctx.class_sub_chunk
            && std::ptr::eq(Arc::as_ptr(chunk_code), code)
        {
            (chunk_code.clone(), chunk_fns.clone(), true)
        } else {
            return false;
        };
        let Some(plan) = code.sub_decl_plans.get(idx as usize) else {
            return false;
        };
        let package = self.current_package_sym();
        // The hoist pass's copy carries no traits; it defers with the
        // in-sequence declaration the log lists (the same site).
        let native_trait = if plan.pass.hoisted && plan.custom_traits.is_empty() {
            plan.fingerprint
                .is_some_and(crate::runtime::begin_replay::trait_deferral_listed)
        } else {
            !plan.custom_traits.is_empty() && native_trait_defers(plan)
        };
        if package == crate::symbol::wk::global_package()
            || plan.name_chunk.is_some()
            || plan.frame_lexical.is_some()
            || plan.block_operator_set.is_some()
            || plan.supersede
            || plan.scope == crate::ast::SubScope::Our
            || (!plan.custom_traits.is_empty() && !native_trait)
            || plan.pass.declarator != crate::ast::RoutineDeclarator::Sub
            // A class body's hoisted and in-sequence copies are separate
            // chunks: a `multi` family's candidates would pend apart.
            || (in_class_body && plan.multi)
            || plan.pass.nested_scope
            || plan.pass.lexical_hoist
            || !plan.signature_alternates.is_empty()
            || !plan.lexsub_free_aliases.is_empty()
            || (plan.site.0 != 0 && !self.dispatch.wraps.read().site_prototypes.is_empty())
            || crate::runtime::inline_package_subs::INLINE_PACKAGE_SUB_MARKERS
                .load(std::sync::atomic::Ordering::Relaxed)
        {
            return false;
        }
        let name = plan.name.resolve();
        let exports =
            (plan.is_export || !plan.export_tags.is_empty()) && !self.module.suppress_exports;
        if name == "MAIN"
            || name == "EXPORT"
            || name.contains(':')
            || Self::is_monkey_see_no_eval_routine(&name)
            || !plan.param_defs.iter().all(|p| {
                p.sub_signature.is_none()
                    && p.code_signature.is_none()
                    && p.where_constraint.is_none()
                    && p.traits
                        .iter()
                        .all(|t| crate::parser::is_builtin_param_trait(t))
            })
            // A parameter type the declaring scope aliases (`constant T =
            // ...`, an imported type term) is resolved against that scope,
            // which a replay no longer has: only a signature whose spellings
            // name no alias defers, and its replay skips the alias pass. A
            // deferred `is native` declaration instead carries its alias pass
            // run here (`resolved_signatures`).
            || (!native_trait && (plan.return_type.is_some()
                || plan.param_defs.iter().any(|p| p.type_constraint.is_some()))
                && (!self
                    .frame_signature_type_aliases(
                        code,
                        &plan.param_defs,
                        plan.return_type.as_deref(),
                    )
                    .is_empty()
                    || self
                        .canonical_signature_param_types_with(&plan.param_defs, &[])
                        .is_some()
                    || plan
                        .return_type
                        .as_deref()
                        .is_some_and(|rt| self.declared_type_alias_target_with(rt, &[]).is_some())))
            // An export stash body (`package EXPORT::DEFAULT { ... }`) and an
            // `our`-scoped proto export through the package itself.
            || Self::export_stash_tag(package.as_str()).is_some()
            // A plain sub declared in a block or routine of the mainline is
            // block-lexical (its `&name` binds in that scope); a replay could
            // not bind it there.
            // Only a declaration at the unit's own top level defers: a replay
            // re-creates that context (no routine or block frame, outside any
            // `EVAL`), not a nested one.
            || (!in_class_body && !self.at_unit_top_level_for_deferral())
            || (plan.multi && self.is_our_scoped_proto(&name))
            // A declarator doc attaches while the unit's docs are in hand.
            || (!ctx.documented.is_empty() && ctx.documented.contains(&format!("&{name}")))
            || plan.compiled_routine_keys.len() != 1
            || fns_arc
                .get_lazy(&plan.compiled_routine_keys[0])
                .is_none_or(|f| f.has_nested_exports())
        {
            return false;
        }
        let key = crate::qualified::qualified(package, plan.name);
        let base = pending_base_of(key);
        // The export aliases the registration will install: those of this
        // declaration's own `is export`, or, for a candidate of a family an
        // earlier declaration exported, the family's recorded tags.
        let alias_tags: Option<Vec<String>> = if exports {
            Some(plan.export_tags.clone())
        } else if plan.multi && !self.module.suppress_exports {
            self.module
                .world
                .exported_subs
                .read()
                .get(package.as_str())
                .and_then(|exports| exports.get(name.as_str()))
                .map(|tags| tags.iter().cloned().collect())
        } else {
            None
        };
        if plan.multi && !exports && alias_tags.is_none() {
            self.note_joined_family(package, &name);
        }
        let alias_keys = alias_tags
            .as_deref()
            .map(|tags| {
                self.module
                    .export_alias_family_keys(package.as_str(), &name, tags)
            })
            .unwrap_or_default();
        let unit_module = self.module.declared_unit_module_here().cloned();
        let suppress_exports = self.module.suppress_exports;
        let unit = self.current_unit;
        let loading_module = self.module.module_load_stack.last().cloned();
        let source_file = self.env().get("?FILE").cloned();
        let resolved_signatures = if native_trait && !plan.pass.hoisted {
            vec![(
                idx,
                self.resolve_signature_aliases(code, &plan.param_defs, plan.return_type.as_deref()),
            )]
        } else {
            Vec::new()
        };
        let mut routines = self.types.routines_mut();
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
            unit_module,
            suppress_exports,
            multi: plan.multi,
            alias_keys,
            resolved_signatures,
        });
        drop(routines);
        // What `import_module` and the export-stash reads validate against is
        // recorded now; only the aliases wait for the registration.
        if exports {
            let tags: &[String] = if plan.export_tags.is_empty() {
                &["DEFAULT".to_string()]
            } else {
                &plan.export_tags
            };
            if !self
                .module
                .export_tags_recorded(package.as_str(), &name, tags)
            {
                self.record_export_metadata(package.as_str(), &name, tags);
            }
        }
        // As the eager registration does: name-keyed memos of `base` go.
        if first {
            self.invalidate_fn_resolution_for_keys([key]);
        }
        true
    }

    /// For a routine read by its sigiled name (`&name`, as `CALLERS::<&name>`
    /// reads it): register every routine deferred under its base first. Any
    /// other name does nothing.
    // Cost: O(1) unless `name` is a routine's and something is pending.
    pub(crate) fn materialize_pending_code_name(&mut self, name: &str) {
        if let Some(routine) = name.strip_prefix('&')
            && self.types.routines().functions.has_pending()
        {
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(routine),
            ));
        }
    }

    /// Register every routine deferred under `base`.
    // Cost: O(1) when nothing is pending; otherwise each deferred
    // declaration's ordinary registration.
    pub(crate) fn materialize_pending_base(&mut self, base: Symbol) {
        if !self.types.routines().functions.has_pending_base(base) {
            return;
        }
        // The imports of the family run after it registered (ADR-21203
        // §2.4); both leave the table first, so the registration code sees
        // nothing pending under the base.
        let ((entries, aliases), window) = self.types.take_for_materialization(|table| {
            (table.take_pending_base(base), table.take_aliases_base(base))
        });
        for entry in entries {
            self.replay_pending_registration(entry);
        }
        for alias in aliases {
            self.replay_import_alias(alias);
        }
        self.types.end_materialization(window);
    }

    /// Register every routine deferred directly under `package`.
    // Cost: O(p), p = pending entries, plus each taken declaration's
    // registration.
    pub(crate) fn materialize_pending_under(&mut self, package: &str) {
        // Taking moves the registry write generation, which drops every method
        // plan and type memo: only when something is pending there.
        if !self.types.routines().functions.has_pending_under(package) {
            return;
        }
        let ((entries, aliases), window) = self.types.take_for_materialization(|table| {
            let entries = table.take_pending_under(package);
            let mut aliases = table.take_aliases_under(package);
            // A taken family's imports leave with it: run inside its replay,
            // they would see the family half registered.
            for entry in &entries {
                aliases.extend(table.take_aliases_base(pending_base_of(entry.key)));
            }
            (entries, aliases)
        });
        for entry in entries {
            self.replay_pending_registration(entry);
        }
        for alias in aliases {
            self.replay_import_alias(alias);
        }
        self.types.end_materialization(window);
    }

    /// Register what is deferred under every package an indirect name
    /// (`::("A::B::c")`) walks through, whose stashes the lookup reads.
    // Cost: O(1) when nothing is pending; otherwise O(s · p), s = the name's
    // segments, p = pending entries.
    pub(crate) fn materialize_pending_for_indirect(&mut self, name: &str) {
        if !self.types.routines().functions.has_pending() {
            return;
        }
        // `::('&name')` / `::('&Pkg::name')` names a routine: its own base
        // name too.
        if let Some(routine) = name.strip_prefix('&') {
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(routine),
            ));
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
        if !self.types.routines().functions.has_pending() {
            return;
        }
        let ((entries, aliases), window) = self
            .types
            .take_for_materialization(|table| (table.take_all_pending(), table.take_all_aliases()));
        for entry in entries {
            self.replay_pending_registration(entry);
        }
        for alias in aliases {
            self.replay_import_alias(alias);
        }
        self.types.end_materialization(window);
    }

    fn replay_pending_registration(&mut self, entry: PendingRegistration) {
        let keys_before = self.types.pending_entry_installed_keys(&entry);
        let saved_package = self.current_package_sym();
        let saved_unit = self.current_unit;
        self.set_current_package_sym(entry.package);
        self.current_unit = entry.unit;
        self.module.registration_materializing += 1;
        let saved_unit_modules = std::mem::replace(
            &mut self.module.unit_module_loading_stack,
            entry.unit_module.iter().cloned().collect(),
        );
        let saved_suppress =
            std::mem::replace(&mut self.module.suppress_exports, entry.suppress_exports);
        // The declaration was deferred at its unit's top level; the first
        // lookup may come from anywhere (a routine, a block, an `EVAL`).
        let saved_context = self.enter_replay_context(pending_base_of(entry.key));
        let loading = entry.loading_module.clone();
        let saved_file = self.env().get("?FILE").cloned();
        if let Some(file) = &entry.source_file {
            self.env_mut().insert("?FILE".to_string(), file.clone());
        }
        if let Some(module) = &loading {
            self.module.module_load_stack.push(module.clone());
        }
        // The hoist pass registers a declaration early so a call above it
        // resolves; a replay runs after the whole unit, so the source-order
        // ops alone register it (the hoisted ones only when nothing else was
        // deferred).
        let hoisted = |idx: u32| {
            entry
                .code
                .sub_decl_plans
                .get(idx as usize)
                .is_some_and(|plan| plan.pass.hoisted)
        };
        let in_sequence = entry.ops.iter().any(|idx| !hoisted(*idx));
        for idx in &entry.ops {
            if in_sequence && hoisted(*idx) {
                continue;
            }
            let resolved = entry
                .resolved_signatures
                .iter()
                .find(|(i, _)| i == idx)
                .map(|(_, r)| r.clone());
            let result = crate::runtime::function_table_pending::with_replay_signature(
                *idx,
                &entry.code,
                resolved,
                || self.exec_register_sub_op(&entry.code, *idx, &entry.fns),
            );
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
        self.leave_replay_context(saved_context);
        self.module.suppress_exports = saved_suppress;
        self.module.unit_module_loading_stack = saved_unit_modules;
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
        // The load that deferred it would have recorded the keys as its
        // module's routines (ADR-21203 §2.3).
        let installed: Vec<Symbol> = self
            .types
            .pending_entry_installed_keys(&entry)
            .into_iter()
            .filter(|key| !keys_before.contains(key))
            .collect();
        let mut registered = self.module.world.module_registered_functions.write_guard();
        let registered = crate::runtime::cow_table_mut(&mut registered);
        registered.extend(installed);
    }
}

/// Whether a declaration's only trait is an `is native` that the module's
/// BEGIN log lists as confined to the declaration (ADR-18012 S2b), with an
/// argument that only reads a value: the registration, trait included,
/// then waits for the first lookup of the name, like a trait-less one.
// Cost: O(1) plus O(a), a = ops of the trait argument's chunk.
fn native_trait_defers(plan: &crate::opcode::CompiledSubDeclPlan) -> bool {
    let [(trait_name, arg)] = &plan.custom_traits[..] else {
        return false;
    };
    trait_name == "native"
        && plan
            .fingerprint
            .is_some_and(crate::runtime::begin_replay::trait_deferral_listed)
        && arg.as_ref().is_none_or(trait_arg_only_reads)
}

/// Whether evaluating a trait argument only reads a value (a literal, a
/// `&name`): running it later observes and changes nothing more.
// Cost: O(a), a = ops of the argument's chunk.
fn trait_arg_only_reads(arg: &crate::opcode::DeclTraitArg) -> bool {
    match arg {
        crate::opcode::DeclTraitArg::Literal(_) => true,
        crate::opcode::DeclTraitArg::Ast(expr) => {
            matches!(&**expr, crate::ast::Expr::Literal(_))
        }
        // `LexImportCall` only prefixes a call, and this chunk has none.
        crate::opcode::DeclTraitArg::Compiled(chunk) => chunk.code.ops.iter().all(|op| {
            matches!(
                op,
                OpCode::GetCodeVar(_)
                    | OpCode::LoadConst(_)
                    | OpCode::SetTopic
                    | OpCode::LexImportCall { .. }
            )
        }),
    }
}

/// Whether [`crate::runtime::type_state::TypeState::take_for_materialization`] opened a window that
/// [`crate::runtime::type_state::TypeState::end_materialization`] has to close.
#[must_use]
struct MaterializationWindow(bool);

impl crate::runtime::type_state::TypeState {
    /// Take deferred registrations out of the functions table with `take`,
    /// opening a materialization window when this is the outermost one and
    /// another thread may read this context's tables.
    ///
    /// Between the take and the end of the replays the tables hold neither
    /// the taken entries nor their registrations. A closure created here and
    /// run on a worker installs this context's current tables
    /// (`routine_context`), so a worker calling a deferred routine of the
    /// same unit then found nothing (`Unknown function: _diag`, #22503). The
    /// window records the tables from before the take
    /// ([`RoutineTables::materializing_from`](crate::runtime::routine_tables::RoutineTables::materializing_from)),
    /// which such a reader takes instead.
    ///
    /// Only opened once a thread has been spawned: until then no other
    /// thread can read these tables, and the window costs a copy of the
    /// routine tables.
    // Cost: O(1) plus `take`; with a window, one copy of the routine tables.
    fn take_for_materialization<R>(
        &mut self,
        take: impl FnOnce(&mut crate::runtime::function_table::FunctionTable) -> R,
    ) -> (R, MaterializationWindow) {
        let mut routines = self.routines_mut();
        let window =
            if crate::runtime::any_thread_spawned() && routines.materializing_from.is_none() {
                let before = routines.current_arc();
                routines.deref_mut_tables().materializing_from = Some(before);
                MaterializationWindow(true)
            } else {
                MaterializationWindow(false)
            };
        let taken = take(crate::runtime::cow_table_mut(&mut routines.functions));
        (taken, window)
    }

    /// Close the window [`Self::take_for_materialization`] opened, if it
    /// opened one.
    // Cost: O(1).
    fn end_materialization(&mut self, window: MaterializationWindow) {
        if window.0 {
            self.routines_mut().materializing_from = None;
        }
    }

    /// The materialized keys `entry`'s declaration owns: its key and alias
    /// keys, and for a `multi` every candidate key of those families.
    // Cost: O(a · k), a = the entry's key families, k = interned names spelled
    // like one of their candidates.
    fn pending_entry_installed_keys(&self, entry: &PendingRegistration) -> Vec<Symbol> {
        let functions = &self.routines().functions;
        let mut keys = Vec::new();
        for key in entry.keys() {
            if functions.materialized_contains(*key) {
                keys.push(*key);
            }
            if entry.multi {
                let family = key.as_str();
                keys.extend(
                    crate::qualified_tail_index::names_in_family(family)
                        .into_iter()
                        .filter(|k| {
                            k.as_str()
                                .strip_prefix(family)
                                .is_some_and(|rest| rest.starts_with('/'))
                                && functions.materialized_contains(*k)
                        }),
                );
            }
        }
        keys
    }
}
