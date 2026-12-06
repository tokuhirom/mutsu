//! Apply a validated static multi insertion from a compiled module's effect
//! log. Its caller still performs source-order export and lexical bookkeeping.

use super::*;
use crate::runtime::registration_replay::SiteRecord;

impl Interpreter {
    /// Apply only when every registry key the cold run inserted is still
    /// vacant, the family's existing candidates belong to this module, and
    /// every type name resolves to the recorded spelling. Any changed input
    /// takes the ordinary registration path.
    // Cost: O(k + p + f), k = inserted keys, p = parameters, f = family keys.
    pub(crate) fn apply_recorded_multi_sub(
        &mut self,
        plan: &crate::opcode::CompiledSubDeclPlan,
        compiled_fns: &crate::opcode::CompiledFns,
        record: &SiteRecord,
    ) -> Option<Vec<Symbol>> {
        if record.keys.is_empty()
            || record.keys.len() > 2
            || !self.multi_twin_context_is_plain(plan.name.as_str())
        {
            return None;
        }
        let package = self.current_package();
        let name = plan.name.as_str();
        let prefix = format!("{package}::{name}/");
        if record.keys.iter().any(|key| !key.as_str().starts_with(&prefix)) {
            return None;
        }
        let source_file = self.executing_source_file_for_module_load();
        {
            let routines = self.routines();
            if record.keys.iter().any(|key| routines.functions.contains_key(key)) {
                return None;
            }
            let family = self.current_package_qualified(name);
            if routines.functions.family_keys(family).iter().any(|key| {
                routines.functions.get(key).is_some_and(|def| {
                    def.source_file.as_deref() != source_file.as_deref()
                })
            }) {
                return None;
            }
        }
        let written_params = if plan.param_defs.is_empty() {
            &plan.routine_metadata.effective_param_defs
        } else {
            &plan.param_defs
        };
        if written_params.len() != record.resolved_types.len() {
            return None;
        }
        let mut params = written_params.to_vec();
        for (written, resolved) in params.iter_mut().zip(&record.resolved_types) {
            let now = written.type_constraint.as_ref().map(|name| {
                let name = name.replace("::?CLASS", &package);
                self.resolve_method_type_name(&package, &name)
            });
            if &now != resolved {
                return None;
            }
            written.type_constraint.clone_from(resolved);
        }
        if params
            .iter()
            .any(|param| param.type_constraint.as_ref().is_some_and(|name| name.contains('[')))
        {
            return None;
        }
        let shape = super::registration_multi_key::multi_candidate_key_shape(&plan.params, &params);
        let arity_key = format!("{package}::{name}/{}", shape.arity);
        let typed_key = shape
            .has_types
            .then(|| format!("{arity_key}:{}", shape.types.join(",")));
        let matches_base = |key: Symbol, base: &str, suffix_ok: bool| {
            let text = key.as_str();
            text == base
                || (suffix_ok
                    && text.strip_prefix(base).is_some_and(|tail| {
                        tail.strip_prefix("__m").is_some_and(|number| {
                            !number.is_empty() && number.bytes().all(|c| c.is_ascii_digit())
                        })
                    }))
        };
        if record.keys.iter().enumerate().any(|(index, key)| {
            record.keys[..index].contains(key)
                || !matches_base(*key, &arity_key, !shape.has_types)
                    && !typed_key
                        .as_ref()
                        .is_some_and(|base| matches_base(*key, base, true))
        }) {
            return None;
        }
        let lazy = plan
            .compiled_routine_keys
            .first()
            .and_then(|key| compiled_fns.get_lazy(key))?;
        let body_fp_cache = std::sync::OnceLock::new();
        let _ = body_fp_cache.set(plan.routine_metadata.body_fingerprint);
        let body_facts_cache = std::sync::OnceLock::new();
        let _ = body_facts_cache.set(plan.routine_metadata.body_facts);
        let mut def = FunctionDef {
            package: Symbol::intern(&package),
            name: plan.name,
            params: plan.params.clone(),
            param_defs: params,
            body: Vec::new(),
            is_test_assertion: false,
            is_hidden_from_backtrace: plan.is_hidden_from_backtrace,
            is_implementation_detail: false,
            is_cached: false,
            is_rw: plan.is_rw,
            is_raw: plan.is_raw,
            declarator: crate::ast::RoutineDeclarator::Sub,
            empty_sig: plan.routine_metadata.empty_sig,
            is_stub: plan.routine_metadata.is_stub,
            return_type: None,
            is_default: false,
            deprecated_message: None,
            op_prec: None,
            source_file,
            source_line: None,
            decl_order: crate::runtime::compile_time_use::parse_decl_order(&plan.custom_traits)
                .unwrap_or_else(crate::runtime::resolution::next_decl_order),
            compiled: None,
            dispatchee: None,
            body_fp_cache,
            captured_readonly: Some(self.capture_declaring_readonly_state()),
            body_facts_cache,
            routine_cell: Default::default(),
        };
        def.compiled = Some(Arc::new(crate::compiled_lazy::RoutineBody::adapted_to(
            lazy.clone(),
            crate::compiled_lazy::AdaptInputs::of(&def),
        )));
        let installed = self.install_multi_candidate(name, &def);
        self.mark_my_scoped_package_item(self.current_package_qualified(name).to_string());
        self.note_registration_callable_id(&package, name);
        crate::runtime::registration_replay::trace_site(record.site, "replayed");
        Some(installed)
    }
}
